import Models.*
import org.virtuslab.yaml.*
import org.virtuslab.yaml.Node.*
import zio.*
import zio.direct.*

object SkillParser:

  private val frontmatterDelimiter = "---"

  def extractFrontmatter(content: String): Option[String] =
    val lines = content.linesIterator.toList
    lines match
      case head :: tail if head.trim == frontmatterDelimiter =>
        val endIdx = tail.indexWhere(_.trim == frontmatterDelimiter)
        Option.when(endIdx >= 0)(tail.take(endIdx).mkString("\n"))
      case _ => None

  private def fail(reason: String) = SkillError.InvalidSkillMd(reason)

  // YAML parsers recurse per level of nesting, and a StackOverflowError is fatal to the JVM (ZIO exits
  // on it): scala-yaml here overflows near 1,500 levels and snakeyaml-engine (the MCP server's, reading
  // published skills) near 1,000. The size limit also bounds block nesting, whose indentation grows
  // with depth.
  val maxFrontmatterChars = 16 * 1024
  val maxFlowDepth = 32

  // the Agent Skills specification's limit
  val maxDescriptionChars = 1024

  private def flowDepth(yaml: String): Int =
    yaml.foldLeft((0, 0)):
      case ((depth, max), '[' | '{') => (depth + 1, math.max(max, depth + 1))
      case ((depth, max), ']' | '}') => (math.max(depth - 1, 0), max)
      case (acc, _) => acc
    ._2

  // Compact block sequences (`- - - x`) nest one level per two characters, within the size limit and
  // without brackets, so an overflow is also caught here, where the parser runs, before ZIO sees it.
  private def parseYaml(yaml: String): Either[SkillError, Node] =
    try yaml.asNode.left.map(e => fail(s"Invalid YAML: ${e.msg}"))
    catch case _: StackOverflowError => Left(fail(s"YAML frontmatter is nested too deeply"))

  private def checkLimits(yaml: String): IO[SkillError, Unit] =
    if yaml.length > maxFrontmatterChars then ZIO.fail(fail(s"YAML frontmatter is longer than $maxFrontmatterChars characters"))
    else if flowDepth(yaml) > maxFlowDepth then ZIO.fail(fail(s"YAML frontmatter is nested more than $maxFlowDepth levels"))
    else ZIO.unit

  private def requireScalar(mappings: Map[Node, Node], field: String): IO[SkillError, String] =
    ZIO.fromOption:
      mappings.collectFirst:
        case (ScalarNode(key, _), ScalarNode(value, _)) if key == field => value
    .orElseFail(fail(s"Missing required field: $field"))

  def parse(content: String): IO[SkillError, SkillMeta] =
    defer:
      val yamlStr = ZIO.fromOption(extractFrontmatter(content))
        .orElseFail(fail("No YAML frontmatter found")).run
      checkLimits(yamlStr).run
      val node = ZIO.fromEither(parseYaml(yamlStr)).run
      val mappings = node match
        case MappingNode(m, _) => ZIO.succeed(m).run
        case _                 => ZIO.fail(fail("YAML frontmatter must be a mapping")).run

      val name = requireScalar(mappings, "name").run
      val description = requireScalar(mappings, "description").run
      ZIO.fail(fail(s"description must be at most $maxDescriptionChars characters"))
        .when(description.length > maxDescriptionChars).run

      val licenseNode = mappings.collectFirst:
        case (ScalarNode(key, _), value) if key == "license" => value
      val (spdxIds, rawLicense) = licenseNode match
        case Some(ScalarNode(id, _))       => (List(id), Some(id))
        case Some(SequenceNode(nodes, _))  => (nodes.toList.collect { case ScalarNode(v, _) => v }, None)
        case _                             => (Nil, None)

      val allowedTools = mappings.collectFirst:
        case (ScalarNode(key, _), ScalarNode(value, _)) if key == "allowed-tools" => value

      val validatedName = SkillName.validated(name).run
      val licenses = spdxIds.flatMap(Models.licenseFromSpdxId)
      SkillMeta(validatedName, description, licenses, rawLicense, allowedTools)

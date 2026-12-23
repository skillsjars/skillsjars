import com.jamesward.ziohttp.mcp.*
import zio.*

/**
 * The skills of several SkillsJars, each loaded on its own, served as one. When two have the same
 * skill directory the first in `parts` serves it, in the lists and in every read.
 */
final case class SkillsView(parts: Chunk[McpSkillsJars]):

  // each skill's directory URI (`skill://<root>`) and the part serving it, first wins
  private val owners: Chunk[(String, McpSkillsJars)] =
    parts.flatMap(part => part.entries.map(entry => entry.uri.value.stripSuffix("/SKILL.md") -> part)).distinctBy(_._1)

  val entries: Chunk[McpSkillEntry] = parts.flatMap(_.entries).distinctBy(_.uri.value)

  /** The part serving `uri`: a skill's SKILL.md, a file in it, or a directory of it. */
  private def owner(uri: String): Option[McpSkillsJars] =
    val dir = uri.stripSuffix("/")
    owners.collectFirst { case (root, part) if dir == root || dir.startsWith(root + "/") => part }

  private def at[E, A](uri: String, none: => E)(read: McpSkillsJars => IO[E, A]): IO[E, A] =
    owner(uri).fold(ZIO.fail(none))(read)

  val source: McpSkillsSource[Any] = new McpSkillsSource[Any]:
    def list(params: McpSkillsListParams, ctx: McpRequestContext): IO[McpSkillsSourceError, McpSkillsListResult] =
      params.cursor match
        case None => ZIO.succeed(McpSkillsListResult(entries))
        case Some(cursor) => ZIO.fail(McpSkillsSourceError.InvalidParams(s"Unknown cursor: $cursor"))

    def get(uri: McpSkillUri, ctx: McpRequestContext): IO[McpSkillsSourceError, McpSkillEntry] =
      at(uri.value, McpSkillsSourceError.InvalidParams(s"Unknown skill: ${uri.value}"))(_.source.get(uri, ctx))

  val directory: McpSkillsDirectorySource[Any] = new McpSkillsDirectorySource[Any]:
    def read(params: ResourceDirectoryReadParams, ctx: McpRequestContext): IO[McpSkillsSourceError, ResourcesListResult] =
      at(params.uri, McpSkillsSourceError.InvalidParams(s"Not a directory resource: ${params.uri}"))(_.directory.read(params, ctx))

  val resources: McpResourceSource[Any] = new McpResourceSource[Any]:
    def listResources(ctx: McpToolContext): UIO[Chunk[ResourceDefinition]] =
      ZIO.foreach(parts)(part => part.resources.listResources(ctx).map(_.filter(r => owner(r.uri).exists(_ eq part)))).map(_.flatten)

    def listResourceTemplates(ctx: McpToolContext): UIO[Chunk[ResourceTemplateDefinition]] = ZIO.succeed(Chunk.empty)

    def readResource(uri: String, ctx: McpToolContext): IO[ToolError, Chunk[ResourceContents]] =
      at(uri, ToolError(s"Resource not found: $uri"))(_.resources.readResource(uri, ctx))

import com.jamesward.zio_mavencentral.MavenCentral
import zio.*
import zio.schema.*
import zio.schema.annotation.*

object Models:

  opaque type Org = String
  object Org:
    def apply(s: String): Org = s

    // GitHub's rules for user and organization names
    private val validPattern = raw"[A-Za-z0-9](?:[A-Za-z0-9-]{0,38})".r

    def isValid(s: String): Boolean = validPattern.matches(s)

  opaque type Repo = String
  object Repo:
    def apply(s: String): Repo = s

    // GitHub's rules for repository names
    private val validPattern = raw"[A-Za-z0-9._-]{1,100}".r

    def isValid(s: String): Boolean = validPattern.matches(s) && s != "." && s != ".."

  opaque type SkillName = String
  object SkillName:
    def apply(s: String): SkillName = s

    private val validPattern = raw"[a-z0-9-]+".r

    def validated(s: String): IO[SkillError, SkillName] =
      if s.isEmpty then ZIO.fail(SkillError.InvalidSkillMd("Skill name must not be empty"))
      else if s.length > 64 then ZIO.fail(SkillError.InvalidSkillMd("Skill name must be 1-64 characters"))
      else if s.startsWith("-") || s.endsWith("-") then ZIO.fail(SkillError.InvalidSkillMd("Skill name must not start or end with a hyphen"))
      else if s.contains("--") then ZIO.fail(SkillError.InvalidSkillMd("Skill name must not contain consecutive hyphens"))
      else if !validPattern.matches(s) then ZIO.fail(SkillError.InvalidSkillMd("Skill name may only contain lowercase alphanumeric characters and hyphens"))
      else ZIO.succeed(s)

  case class License(name: String, url: String)

  val spdxLicenses: Map[String, License] = Map(
    "MIT" -> License("MIT License", "https://opensource.org/licenses/MIT"),
    "Apache-2.0" -> License("Apache License 2.0", "https://www.apache.org/licenses/LICENSE-2.0"),
    "GPL-2.0" -> License("GNU General Public License v2.0", "https://www.gnu.org/licenses/old-licenses/gpl-2.0.html"),
    "GPL-3.0" -> License("GNU General Public License v3.0", "https://www.gnu.org/licenses/gpl-3.0.html"),
    "BSD-2-Clause" -> License("BSD 2-Clause License", "https://opensource.org/licenses/BSD-2-Clause"),
    "BSD-3-Clause" -> License("BSD 3-Clause License", "https://opensource.org/licenses/BSD-3-Clause"),
    "MPL-2.0" -> License("Mozilla Public License 2.0", "https://www.mozilla.org/en-US/MPL/2.0/"),
    "ISC" -> License("ISC License", "https://opensource.org/licenses/ISC"),
    "LGPL-2.1" -> License("GNU Lesser General Public License v2.1", "https://www.gnu.org/licenses/old-licenses/lgpl-2.1.html"),
    "LGPL-3.0" -> License("GNU Lesser General Public License v3.0", "https://www.gnu.org/licenses/lgpl-3.0.html"),
    "AGPL-3.0" -> License("GNU Affero General Public License v3.0", "https://www.gnu.org/licenses/agpl-3.0.html"),
    "Unlicense" -> License("The Unlicense", "https://unlicense.org/"),
  )

  def licenseFromSpdxId(id: String): Option[License] = spdxLicenses.get(id)

  case class SkillMeta(name: SkillName, description: String, licenses: List[License], rawLicense: Option[String] = None, allowedTools: Option[String] = None)

  case class ValidatedSkill(
    location: SkillLocation,
    skillDir: java.io.File,
    files: List[SkillFile],
    meta: SkillMeta,
    gav: MavenCentral.GroupArtifactVersion,
    licenses: NonEmptyChunk[License],
  )

  case class SkillLocation(org: Org, repo: Repo, path: List[String]):
    def skillName: SkillName = if path.isEmpty then repo else path.last

  case class SkillsJar(groupId: MavenCentral.GroupId, artifactId: MavenCentral.ArtifactId, versions: Seq[MavenCentral.Version], name: String, description: String, securityScanned: Boolean, allowedTools: Map[String, String] = Map.empty)

  case class SkillsJarSource(groupId: MavenCentral.GroupId, artifactId: Option[MavenCentral.ArtifactId], excludeArtifacts: List[String], securityScanned: Boolean):
    def isExcluded(aid: MavenCentral.ArtifactId): Boolean =
      excludeArtifacts.exists(pattern => globMatches(pattern, aid.toString))

  private def globMatches(pattern: String, value: String): Boolean =
    val regex = ("^" + pattern.replace("*", ".*") + "$").r
    regex.matches(value)

  val skillsJarSourceConfig: Config[SkillsJarSource] =
    (Config.string("group-id") ++
      Config.string("artifact-id").optional ++
      Config.listOf("exclude-artifacts", Config.string).withDefault(Nil) ++
      Config.boolean("security-scanned")).map: (gid, aid, excludes, scanned) =>
      SkillsJarSource(MavenCentral.GroupId(gid), aid.map(MavenCentral.ArtifactId(_)), excludes, scanned)

  val skillsJarSourcesConfig: Config[List[SkillsJarSource]] =
    Config.listOf("sources", skillsJarSourceConfig)

  enum Severity derives Schema:
    case Critical, High, Medium, Low

  enum ScanCategory derives Schema:
    @caseName("PROMPT_INJECTION") case PromptInjection
    @caseName("SEMANTIC_MISMATCH") case SemanticMismatch
    @caseName("INTENT_CLASSIFICATION") case IntentClassification
    @caseName("SUBTLE_INJECTION") case SubtleInjection
    @caseName("CROSS_SKILL_POISONING") case CrossSkillPoisoning
    @caseName("MALICIOUS_CODE") case MaliciousCode

  case class SecurityFinding(category: ScanCategory, severity: Severity, description: String) derives Schema

  case class DeployError(org: Org, repo: Repo, kind: RepoErrorKind)

  // these are errors that can happen before the DeployJob is created
  enum RepoErrorKind:
    case NotFound
    case NoSkillsDirectory
    case OverlappingSkills(path1: List[String], path2: List[String])
    case SameArtifact(path1: List[String], path2: List[String])
    case InvalidName
    case InvalidVersion
    case InvalidTag
    case TagNotFound
    case VersionAndTag
    case TooLarge(reason: String)
    case Busy
    // a bug here, logged as an ERROR
    case Unexpected

  // these are errors that can happen after the DeployJob is created
  enum DeployJobError:
    case NoPublishableSkills(results: Map[SkillName, SkillError])
    case PublishFailed(reason: String)

  enum SkillResult:
    case Success(gav: MavenCentral.GroupArtifactVersion)
    case Skipped(reason: SkillError)

  enum SkillError:
    case InvalidSkillMd(reason: String)
    case InvalidComponent(component: String, reason: String)
    case DuplicateVersion(gav: MavenCentral.GroupArtifactVersion)
    case NoLicense
    case ScanInferenceError(reason: String)
    case ScanParseError(reason: String)
    case SecurityBlocked(findings: Map[String, List[SecurityFinding]])
    case UnsafeFile(path: String, reason: String)
    case TooLarge(reason: String)

  enum DeployJobStatus:
    case Running
    case Done(results: Map[SkillName, SkillResult])
    case Failed(error: DeployJobError)


  enum BuildTool(val label: String, val param: String):
    case Maven extends BuildTool("Maven", "maven")
    case Gradle extends BuildTool("Gradle", "gradle")
    case Sbt extends BuildTool("sbt", "sbt")

  object BuildTool:
    def parse(s: String): Either[String, BuildTool] =
      BuildTool.values.find(_.param == s.toLowerCase).toRight(s"Invalid build tool: $s")

    given Schema[BuildTool] = Schema[String].transformOrFail(parse, bt => Right(bt.param))

  given CanEqual[Org, Org] = CanEqual.derived
  given CanEqual[Repo, Repo] = CanEqual.derived
  given CanEqual[SkillName, SkillName] = CanEqual.derived
  given CanEqual[License, License] = CanEqual.derived
  given CanEqual[DeployError, DeployError] = CanEqual.derived
  given CanEqual[RepoErrorKind, RepoErrorKind] = CanEqual.derived
  given CanEqual[BuildTool, BuildTool] = CanEqual.derived
  given CanEqual[DeployJobStatus, DeployJobStatus] = CanEqual.derived
  given CanEqual[Severity, Severity] = CanEqual.derived
  given CanEqual[ScanCategory, ScanCategory] = CanEqual.derived
  given CanEqual[SkillResult, SkillResult] = CanEqual.derived
  given CanEqual[SkillError, SkillError] = CanEqual.derived

  def sanitize(s: String): String =
    s.toLowerCase.replaceAll("[^a-z0-9_-]", "").replaceAll("^[-_]+|[-_]+$", "")

  val groupId: MavenCentral.GroupId = MavenCentral.GroupId("com.skillsjars")

  def artifactIdFor(org: Org, repo: Repo, path: List[String] = List.empty): IO[SkillError.InvalidComponent, MavenCentral.ArtifactId] =
    val components = List(org: String, repo: String) ++ path
    components.find(_.contains("__")) match
      case Some(c) => ZIO.fail(SkillError.InvalidComponent(c, "contains '__'"))
      case None =>
        components.find(c => sanitize(c).isEmpty) match
          case Some(c) => ZIO.fail(SkillError.InvalidComponent(c, "has no letters or digits"))
          case None => ZIO.succeed(MavenCentral.ArtifactId(components.map(sanitize).mkString("__")))

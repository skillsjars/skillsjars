import Models.SkillsJar
import com.jamesward.zio_mavencentral.MavenCentral
import com.jamesward.zio_mavencentral.MavenCentral.GroupArtifactVersion
import zio.*

/** A `skill` query parameter of `/mcp`: `groupId:artifactId` (its latest version) or `groupId:artifactId:version`. */
final case class SkillsJarRef(groupId: MavenCentral.GroupId, artifactId: MavenCentral.ArtifactId, version: Option[MavenCentral.Version]):
  override def toString: String = s"$groupId:$artifactId" + version.fold("")(v => s":$v")

object SkillsJarRef:
  private val pattern = raw"([A-Za-z0-9_.-]{1,128}):([A-Za-z0-9_.-]{1,128})(?::([A-Za-z0-9_.-]{1,128}))?".r

  def parse(s: String): Option[SkillsJarRef] = s match
    case pattern(g, a, v) => Some(SkillsJarRef(MavenCentral.GroupId(g), MavenCentral.ArtifactId(a), Option(v).map(MavenCentral.Version(_))))
    case _ => None

/** The SkillsJars an `/mcp` request serves: all of them (their latest versions), or the ones its `skill` parameters name. */
enum McpSelection derives CanEqual:
  case All
  case Only(gavs: NonEmptyChunk[GroupArtifactVersion])

object McpSelection:

  val maxSkills = 32

  enum Error derives CanEqual:
    case Invalid(value: String)
    case TooMany
    case Unknown(ref: SkillsJarRef)
    case UnknownVersion(ref: SkillsJarRef)

    def message: String = this match
      case Invalid(value) => s"`skill` must be groupId:artifactId or groupId:artifactId:version, not: ${value.take(200)}"
      case TooMany => s"At most $maxSkills `skill` parameters"
      case Unknown(ref) => s"$ref isn't a SkillsJar listed on https://www.skillsjars.com"
      case UnknownVersion(ref) => s"$ref isn't a published version"

  /**
   * The selection the `skill` parameters `values` make in `catalog`: each must name a SkillsJar the
   * site lists, at a version it has (or its latest, without one).
   */
  def resolve(values: Chunk[String], catalog: Seq[SkillsJar]): Either[Error, McpSelection] =
    if values.size > maxSkills then Left(Error.TooMany)
    else
      values.foldLeft[Either[Error, Chunk[GroupArtifactVersion]]](Right(Chunk.empty)): (acc, value) =>
        for
          gavs <- acc
          ref  <- SkillsJarRef.parse(value).toRight(Error.Invalid(value))
          sj   <- catalog.find(sj => sj.groupId == ref.groupId && sj.artifactId == ref.artifactId).toRight(Error.Unknown(ref))
          ver  <- ref.version.fold(sj.versions.headOption)(v => sj.versions.find(_ == v)).toRight(Error.UnknownVersion(ref))
        yield gavs :+ GroupArtifactVersion(sj.groupId, sj.artifactId, ver)
      .map(gavs => NonEmptyChunk.fromChunk(gavs.distinct).fold(All)(Only(_)))

  /** The current request's selection, set by `SkillsMcp.routes` around each request it serves. */
  val current: FiberRef[McpSelection] = Unsafe.unsafe(implicit u => FiberRef.unsafe.make[McpSelection](All))

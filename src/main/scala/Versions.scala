import Models.RepoErrorKind
import com.jamesward.zio_mavencentral.MavenCentral

/** The versions of deploys: of a repo's head or one of its commits (dated), or of one of its tags (releases). */
object Versions:

  /** `yyyy_MM_dd-<7 hex digits of the commit>`, from the commit's author date in UTC. */
  opaque type DatedVersion = String
  object DatedVersion:
    private val pattern = raw"\d{4}_\d{2}_\d{2}-[0-9a-f]{7}".r

    given CanEqual[DatedVersion, DatedVersion] = CanEqual.derived

    def parse(s: String): Option[DatedVersion] = Option.when(pattern.matches(s))(s)

    def apply(date: java.time.LocalDate, commit: org.eclipse.jgit.lib.ObjectId): DatedVersion =
      s"${date.format(java.time.format.DateTimeFormatter.ofPattern("yyyy_MM_dd"))}-${commit.abbreviate(7).name()}"

    extension (v: DatedVersion)
      def commit: String = v.takeRight(7)
      def date: String = v.take(10)
      def version: MavenCentral.Version = MavenCentral.Version(v)

  /**
   * A release tag, `v1.2.3` or `1.2.3`, with an optional pre-release (`-rc.1`); its version is the tag
   * without the `v`. The client names it and it becomes a ref and a Maven version, so it's this narrow.
   */
  opaque type GitTag = String
  object GitTag:
    given CanEqual[GitTag, GitTag] = CanEqual.derived

    private val pattern = raw"v?\d{1,9}(?:\.\d{1,9}){0,3}(?:-[0-9A-Za-z]{1,20}(?:\.[0-9A-Za-z]{1,20}){0,3})?".r

    // Maven Central refuses snapshots
    def parse(s: String): Option[GitTag] = Option.when(pattern.matches(s) && !s.toUpperCase.contains("SNAPSHOT"))(s)

    extension (t: GitTag)
      def ref: String = s"refs/tags/$t"
      def version: MavenCentral.Version = MavenCentral.Version(t.stripPrefix("v"))
      /**
       * The tags with this tag's version, it first: `v1.2.3` and `1.2.3`. A deploy page knows only
       * the version, so redeploying it names either.
       */
      def withSameVersion: List[GitTag] = List(t, if t.startsWith("v") then t.stripPrefix("v") else s"v$t")

  enum DeployTarget derives CanEqual:
    case Head
    case Commit(version: DatedVersion)
    case Tag(tag: GitTag)

  object DeployTarget:
    /** From the deploy form's optional `version` (a dated version, to redeploy a commit) and `tag` fields. */
    def parse(version: Option[String], tag: Option[String]): Either[RepoErrorKind, DeployTarget] =
      (version.map(_.trim).filter(_.nonEmpty), tag.map(_.trim).filter(_.nonEmpty)) match
        case (None, None)       => Right(Head)
        case (Some(v), None)    => DatedVersion.parse(v).map(Commit(_)).toRight(RepoErrorKind.InvalidVersion)
        case (None, Some(t))    => GitTag.parse(t).map(Tag(_)).toRight(RepoErrorKind.InvalidTag)
        case (Some(_), Some(_)) => Left(RepoErrorKind.VersionAndTag)

  /**
   * Newest first: releases (tags, and any other version that isn't dated) in Maven version order, then
   * dated versions by date. Anyone can deploy a repo's head, so a dated version never displaces a
   * release its author tagged; within a day dated versions keep their order in `versions`.
   */
  def newestFirst(versions: Seq[MavenCentral.Version]): Seq[MavenCentral.Version] =
    val (dated, releases) = versions.partition(v => DatedVersion.parse(v.toString).isDefined)
    releases.sorted(using MavenCentral.Version.ordering.reverse) ++ dated.sortBy(_.toString.take(10))(using Ordering[String].reverse)

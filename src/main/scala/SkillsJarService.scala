import Models.*
import com.jamesward.zio_mavencentral.MavenCentral
import com.jamesward.zio_mavencentral.MavenCentral.MavenCentralRepo
import zio.*
import zio.cache.*
import zio.config.typesafe.TypesafeConfigProvider
import zio.direct.*
import zio.http.Client

// why do we need this?
case class SkillsJarCache(cache: Cache[String, SkillsJarService.ServiceError, Seq[SkillsJar]])

object SkillsJarService:

  given CanEqual[String, String] = CanEqual.derived

  private val cacheKey = "all"

  enum ServiceError:
    case FetchFailed(reason: String)

  def list: ZIO[SkillsJarCache, ServiceError, Seq[SkillsJar]] =
    ZIO.serviceWithZIO[SkillsJarCache](_.cache.get(cacheKey))

  def search(query: String): ZIO[SkillsJarCache, ServiceError, Seq[SkillsJar]] =
    defer:
      val all = list.run
      val lower = query.toLowerCase
      all.filter: sj =>
        sj.name.toLowerCase.contains(lower) || sj.description.toLowerCase.contains(lower)

  case class NotFound(groupId: MavenCentral.GroupId, artifactId: MavenCentral.ArtifactId)

  def latest(groupId: MavenCentral.GroupId, artifactId: MavenCentral.ArtifactId): ZIO[SkillsJarCache, ServiceError | NotFound, MavenCentral.Version] =
    defer:
      val all = list.run
      ZIO.fromOption(latestOf(all, groupId, artifactId)).orElseFail(NotFound(groupId, artifactId)).run

  // The head of `versions` (Versions.newestFirst) is the latest, matching how UI and Markdown pick the version for snippets.
  def latestOf(skillsJars: Seq[SkillsJar], groupId: MavenCentral.GroupId, artifactId: MavenCentral.ArtifactId): Option[MavenCentral.Version] =
    skillsJars
      .find(sj => sj.groupId == groupId && sj.artifactId == artifactId)
      .flatMap(_.versions.headOption)

  def exists(groupId: MavenCentral.GroupId, artifactId: MavenCentral.ArtifactId, version: MavenCentral.Version): ZIO[MavenCentralRepo, Throwable, Boolean] =
    MavenCentral.artifactExists(groupId, artifactId, version)

  val cacheLayer: ZLayer[Client & MavenCentralRepo, Nothing, SkillsJarCache] =
    ZLayer.fromZIO:
      Cache.makeWith(1, Lookup((_: String) => fetchAllSkillsJars.mapError(e => e))):
        case Exit.Success(_) => 1.hour
        case Exit.Failure(_) => Duration.Zero
      .map(SkillsJarCache(_))

  private def loadSources: Task[List[SkillsJarSource]] =
    ZIO.config(Models.skillsJarSourcesConfig)
      .withConfigProvider(TypesafeConfigProvider.fromResourcePath())

  private def fetchAllSkillsJars: ZIO[Client & MavenCentralRepo, ServiceError, Seq[SkillsJar]] =
    ZIO.scoped:
      defer:
        val sources = loadSources
          .tapError(e => ZIO.logErrorCause(s"application.conf's SkillsJars sources can't be read; listing only ${Models.groupId}", Cause.fail(e)))
          .catchAll(_ => ZIO.succeed(List(SkillsJarSource(Models.groupId, None, Nil, true)))).run
        val allResults = ZIO.foreachPar(sources): source =>
          fetchForSource(source)
            .tapError(e => AppLogging.failure(s"listing the SkillsJars of ${source.groupId} failed", e))
            .option.map(source -> _)
        .run
        // without a whole group (or any source at all) the list would say that published skills don't exist, for
        // the hour it's cached; a failure isn't cached
        val groupFailed = allResults.exists((source, result) => source.artifactId.isEmpty && result.isEmpty)
        ZIO.fail(ServiceError.FetchFailed("Maven Central could not be read")).when(groupFailed || allResults.forall(_._2.isEmpty)).run
        allResults.flatMap(_._2).flatten

  private def fetchForSource(source: SkillsJarSource): ZIO[Client & MavenCentralRepo & Scope, Throwable, Seq[SkillsJar]] =
    source.artifactId match
      case Some(aid) =>
        fetchSkillsJar(source.groupId, aid, source.securityScanned).map(Seq(_))
      case None =>
        defer:
          // Mirror fallback + per-mirror circuit breakers in `MavenCentralRepo`
          // replace the per-call `retryOnServerError` we used in 0.8.x — transient
          // 5xx / 429 / 403 are now handled inside the repo layer.
          val entries = MavenCentral.searchArtifacts(source.groupId)
            .mapBoth(
              {
                case e: Throwable => e
                case _: MavenCentral.GroupIdNotFoundError => RuntimeException(s"${source.groupId} isn't on Maven Central")
              },
              _.value.filterNot(source.isExcluded),
            )
            .run
          val results = ZIO.foreachPar(entries): entry =>
            ZIO.scoped:
              fetchSkillsJar(source.groupId, entry, source.securityScanned)
                .tapError(e => ZIO.logWarningCause(s"skipping ${source.groupId}:$entry, which can't be read", Cause.fail(e)))
                .option
          .run
          ZIO.fail(java.io.IOException(s"none of the ${entries.size} SkillsJars could be read")).when(entries.nonEmpty && results.forall(_.isEmpty)).run
          results.flatten

  private def extractAllowedTools(pomXml: scala.xml.Elem): Map[String, String] =
    val prefix = PomGenerator.propertyPrefix
    (pomXml \ "properties").flatMap(_.child).collect:
      case e: scala.xml.Elem if e.label.startsWith(prefix) && e.label.endsWith(".allowed-tools") =>
        val skillName = e.label.stripPrefix(prefix).stripSuffix(".allowed-tools")
        skillName -> e.text
    .toMap

  private def fetchSkillsJar(groupId: MavenCentral.GroupId, artifactId: MavenCentral.ArtifactId, securityScanned: Boolean): ZIO[Client & MavenCentralRepo & Scope, Throwable, SkillsJar] =
    defer:
      val versions = MavenCentral.searchVersions(groupId, artifactId)
        .mapBoth(
          {
            case e: Throwable => e
            case _: MavenCentral.GroupIdOrArtifactIdNotFoundError => RuntimeException(s"$groupId:$artifactId isn't on Maven Central")
          }, metadata => Versions.newestFirst(metadata.value)).run
      val nameDescAndTools = versions.headOption.fold(ZIO.succeed((artifactId.toString, "", Map.empty[String, String]))): latestVersion =>
        MavenCentral.pom(groupId, artifactId, latestVersion).map: pomXml =>
          val n = (pomXml \ "name").text
          val d = (pomXml \ "description").text
          val tools = extractAllowedTools(pomXml)
          (if n.nonEmpty then n else artifactId.toString, if d.nonEmpty then d else "", tools)
        .catchAll: e =>
          val cause = e match
            case t: Throwable => Cause.fail(t)
            case notFound: MavenCentral.NotFoundError => Cause.fail(notFound)
          ZIO.logWarningCause(s"the POM of $groupId:$artifactId:$latestVersion can't be read; listing it without its description", cause)
            .as((artifactId.toString, "", Map.empty[String, String]))
      .run
      SkillsJar(groupId, artifactId, versions, nameDescAndTools._1, nameDescAndTools._2, securityScanned, nameDescAndTools._3)

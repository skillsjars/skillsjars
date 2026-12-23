import com.jamesward.zio_mavencentral.MavenCentral
import com.jamesward.zio_mavencentral.MavenCentral.{GroupArtifactVersion, MavenCentralRepo}
import com.jamesward.ziohttp.mcp.*
import zio.*
import zio.cache.*
import zio.http.{Client, Handler, Request, Response, Routes, Status}

import java.nio.file.Path

/** Downloads a SkillsJar's jar file. */
trait JarFetcher:
  def fetch(gav: GroupArtifactVersion, target: Path): IO[MavenCentral.NotFoundError | Throwable, Unit]

object JarFetcher:
  final case class Live(client: Client, repo: MavenCentralRepo) extends JarFetcher:
    def fetch(gav: GroupArtifactVersion, target: Path): IO[MavenCentral.NotFoundError | Throwable, Unit] =
      MavenCentral.jarUri(gav.groupId, gav.artifactId, gav.version)
        .flatMap(url => MavenCentral.downloadJar(url, target.toFile))
        .unit
        .provideEnvironment(ZEnvironment(client, repo))

  val live: URLayer[Client & MavenCentralRepo, JarFetcher] = ZLayer.fromFunction(Live(_, _))

/**
 * SkillsJars served at `/mcp` over MCP's Skills extension (`skills/list`, `skills/get`,
 * `resources/directory/read`) and as resources (`resources/list` has each `SKILL.md`,
 * `resources/read` every skill file): the latest version of every SkillsJar the site lists, or
 * only the ones the request's `skill` parameters name (`groupId:artifactId[:version]`, repeated).
 *
 * Each skill is addressed by its directory in the jar, `skill://<org>/<repo>/<path>/SKILL.md`.
 * When two jars have the same directory, the first by coordinates (or in the `skill` parameters)
 * wins; for the latest versions the conflict is logged as an error.
 *
 * The latest versions are loaded when the catalog first differs from what was last loaded: the
 * cache key is the set of latest versions, so a new release reloads them (from [[JarStore]], so
 * only new jars are downloaded). Other versions a request names are loaded one jar at a time and
 * kept up to [[SkillsMcp.maxPinnedBytes]], least recently used out first.
 */
final case class SkillsMcp(
  latest: Cache[Set[GroupArtifactVersion], McpSkillsSourceError, SkillsMcp.Loaded],
  pinned: SkillsMcp.Pinned,
)

object SkillsMcp:

  /** One jar's skills, and the bytes of their files (what holding them costs). */
  final case class Part(gav: GroupArtifactVersion, skills: McpSkillsJars, bytes: Long)

  /** `complete` is false when a jar couldn't be fetched, so the load is retried sooner. */
  final case class Loaded(parts: Chunk[Part], complete: Boolean):
    val view: SkillsView = SkillsView(parts.map(_.skills))

  private val incompleteTtl = 5.minutes
  // the skills held in memory, all of the latest ones; the dyno's heap is 300 MB
  val maxLoadedBytes: Long = 96L * 1024 * 1024
  // and of the other versions requests name
  val maxPinnedBytes: Long = 32L * 1024 * 1024

  val layer: RLayer[JarFetcher, SkillsMcp] =
    JarStore.layer >>> ZLayer.fromZIO:
      for
        store  <- ZIO.service[JarStore]
        latest <- Cache.makeWith(1, Lookup((gavs: Set[GroupArtifactVersion]) => load(gavs).provideEnvironment(ZEnvironment(store)))):
                    case Exit.Success(loaded) => if loaded.complete then Duration.Infinity else incompleteTtl
                    case Exit.Failure(_) => Duration.Zero
        pinned <- Pinned.make(store, maxPinnedBytes)
      yield SkillsMcp(latest, pinned)

  def latestVersions(skillsJars: Seq[Models.SkillsJar]): Set[GroupArtifactVersion] =
    skillsJars.flatMap(sj => SkillsJarService.latestOf(Seq(sj), sj.groupId, sj.artifactId).map(GroupArtifactVersion(sj.groupId, sj.artifactId, _))).toSet

  private val catalog: ZIO[SkillsJarCache, McpSkillsSourceError, Seq[Models.SkillsJar]] =
    SkillsJarService.list
      .tapError(e => ZIO.logError(s"MCP skills: listing SkillsJars failed: $e"))
      .orElseFail(McpSkillsSourceError.Internal("SkillsJars could not be fetched from Maven Central"))

  /** The skills the current request serves ([[McpSelection.current]]). */
  def current: ZIO[SkillsJarCache & SkillsMcp, McpSkillsSourceError, SkillsView] =
    for
      skillsJars <- catalog
      mcp        <- ZIO.service[SkillsMcp]
      latest     <- mcp.latest.get(latestVersions(skillsJars))
      selection  <- McpSelection.current.get
      view       <- selection match
                      case McpSelection.All => ZIO.succeed(latest.view)
                      case McpSelection.Only(gavs) =>
                        ZIO.foreach(Chunk.fromIterable(gavs)): gav =>
                          latest.parts.find(_.gav == gav).fold(mcp.pinned.get(gav))(part => ZIO.some(part))
                        .map(parts => SkillsView(parts.flatten.map(_.skills)))
    yield view

  private def load(gavs: Set[GroupArtifactVersion]): ZIO[JarStore, McpSkillsSourceError, Loaded] =
    ZIO.serviceWithZIO[JarStore](_.withJars(Chunk.fromIterable(gavs).sortBy(_.toString)): fetched =>
      for
        within <- ZIO.foreach(fetched)((gav, jar) => withinLimits(gav, jar)).map(_.flatten)
        // every loaded skill's files are in memory, so all of them together are bounded too
        jars    = within.scanLeft((0L, Option.empty[(GroupArtifactVersion, Path, Long)])):
                    case ((total, _), (gav, jar, bytes)) => (total + bytes, Some((gav, jar, bytes)))
                  .drop(1).collect { case (total, Some(entry)) if total <= maxLoadedBytes => entry }
        _      <- ZIO.logWarning(s"MCP skills: ${within.size - jars.size} SkillsJar(s) over the ${maxLoadedBytes / 1024 / 1024} MB of skills held in memory; skipped")
                    .when(jars.size < within.size)
        _      <- logConflicts(jars.map((gav, jar, _) => gav -> jar))
        parts  <- ZIO.foreach(jars)((gav, jar, bytes) => McpSkillsJars.load(Chunk(jar)).map(Part(gav, _, bytes)))
        loaded  = Loaded(parts, fetched.size == gavs.size)
        _      <- ZIO.logInfo(s"MCP skills: serving ${loaded.view.entries.size} skill(s) from ${parts.size} of ${gavs.size} SkillsJar(s)")
      yield loaded
    )
    .tapErrorCause(cause => ZIO.logErrorCause("MCP skills: loading SkillsJars failed", cause))
    .orElseFail(McpSkillsSourceError.Internal("SkillsJars could not be loaded"))

  /** `jar` and its skills' bytes, or None (logged) if it's larger than a deploy allows. */
  private def withinLimits(gav: GroupArtifactVersion, jar: Path): Task[Option[(GroupArtifactVersion, Path, Long)]] =
    SkillsJarLayout.declaredSizes(jar).flatMap: sizes =>
      if SkillsJarLayout.withinLimits(sizes) then ZIO.some((gav, jar, sizes.sum))
      else ZIO.logWarning(s"MCP skills: $gav is larger than a deploy allows; skipped").as(None)

  /** One jar's skills on its own: None if it's larger than a deploy allows. */
  private def loadOne(gav: GroupArtifactVersion): ZIO[JarStore, McpSkillsSourceError, Option[Part]] =
    ZIO.serviceWithZIO[JarStore](_.withJars(Chunk(gav)): fetched =>
      fetched.headOption match
        case None => ZIO.fail(RuntimeException(s"$gav could not be fetched"))
        case Some((_, jar)) =>
          withinLimits(gav, jar).flatMap(ZIO.foreach(_)((_, _, bytes) => McpSkillsJars.load(Chunk(jar)).map(Part(gav, _, bytes))))
    )
    .tapErrorCause(cause => ZIO.logWarningCause(s"MCP skills: loading $gav failed", cause))
    .orElseFail(McpSkillsSourceError.Internal(s"$gav could not be loaded"))

  /**
   * Parts of versions other than the latest, held up to `maxBytes`, least recently used out first;
   * a part is loaded once however many requests want it at the same time.
   */
  final case class Pinned(store: JarStore, slots: Ref[Map[GroupArtifactVersion, Pinned.Slot]], maxBytes: Long):
    import Pinned.Slot

    def get(gav: GroupArtifactVersion): IO[McpSkillsSourceError, Option[Part]] =
      for
        now    <- Clock.instant
        loaded <- Promise.make[McpSkillsSourceError, Option[Part]]
        next   <- slots.modify: s =>
                    s.get(gav) match
                      case Some(Slot.Held(part, _)) => (ZIO.succeed(part), s.updated(gav, Slot.Held(part, now)))
                      case Some(Slot.Loading(done)) => (done.await, s)
                      case None => (load(gav, loaded), s.updated(gav, Slot.Loading(loaded)))
        part   <- next
      yield part

    // uninterruptible, so a slot doesn't stay Loading when the request that started it goes away
    private def load(gav: GroupArtifactVersion, done: Promise[McpSkillsSourceError, Option[Part]]): IO[McpSkillsSourceError, Option[Part]] =
      loadOne(gav).provideEnvironment(ZEnvironment(store)).onExit:
        case Exit.Success(part) =>
          Clock.instant.flatMap(now => slots.update(s => Pinned.evict(s.updated(gav, Slot.Held(part, now)), maxBytes))) *> done.succeed(part)
        case Exit.Failure(cause) =>
          slots.update(_.removed(gav)) *> done.failCause(cause)
      .uninterruptible

  object Pinned:
    enum Slot:
      case Loading(done: Promise[McpSkillsSourceError, Option[Part]])
      case Held(part: Option[Part], lastUsed: java.time.Instant)

    def make(store: JarStore, maxBytes: Long): UIO[Pinned] = Ref.make(Map.empty[GroupArtifactVersion, Slot]).map(Pinned(store, _, maxBytes))

    /** `slots` without the least recently used held parts that put it over `maxBytes`. */
    def evict(slots: Map[GroupArtifactVersion, Slot], maxBytes: Long): Map[GroupArtifactVersion, Slot] =
      val held = slots.toList.collect { case (gav, h: Slot.Held) => (gav, h.lastUsed, h.part.fold(0L)(_.bytes)) }
      val excess = held.map(_._3).sum - maxBytes
      val oldest = held.sortBy(_._2)
      val evicted = oldest.zip(oldest.scanLeft(0L)(_ + _._3)).takeWhile((_, freedBefore) => freedBefore < excess).map(_._1._1)
      slots -- evicted

  /** A skill directory in more than one jar is served from the first jar (in `jars` order) only. */
  private def logConflicts(jars: Chunk[(GroupArtifactVersion, Path)]): Task[Unit] =
    ZIO.foreach(jars)((gav, jar) => SkillsJarLayout.entryNames(jar).map(names => gav -> SkillsJarLayout.skillRoots(names)))
      .flatMap: roots =>
        ZIO.foreachDiscard(SkillsJarLayout.conflicts(roots).toSeq.sortBy(_._1)): (root, owners) =>
          ZIO.logError(s"MCP skills: META-INF/skills/$root is in ${owners.mkString(", ")}; serving only ${owners.head}")

  private def toolError(error: McpSkillsSourceError): ToolError = error match
    case McpSkillsSourceError.InvalidParams(m) => ToolError(m)
    case McpSkillsSourceError.Internal(m) => ToolError(m)

  private type Env = SkillsJarCache & SkillsMcp

  private val source: McpSkillsSource[Env] = new McpSkillsSource[Env]:
    def list(params: McpSkillsListParams, ctx: McpRequestContext) = current.flatMap(_.source.list(params, ctx))
    def get(uri: McpSkillUri, ctx: McpRequestContext) = current.flatMap(_.source.get(uri, ctx))

  private val directory: McpSkillsDirectorySource[Env] = new McpSkillsDirectorySource[Env]:
    def read(params: ResourceDirectoryReadParams, ctx: McpRequestContext) = current.flatMap(_.directory.read(params, ctx))

  private val resources: McpResourceSource[Env] = new McpResourceSource[Env]:
    // A failed load already logged its cause; the list is empty until a later load succeeds.
    def listResources(ctx: McpToolContext) = current.foldZIO(_ => ZIO.succeed(Chunk.empty), _.resources.listResources(ctx))
    def listResourceTemplates(ctx: McpToolContext) = ZIO.succeed(Chunk.empty)
    def readResource(uri: String, ctx: McpToolContext) = current.mapError(toolError).flatMap(_.resources.readResource(uri, ctx))

  private val instructions: InstructionsSource[Any] = InstructionsSource: ctx =>
    McpSelection.current.get.map: selection =>
      val served = selection match
        case McpSelection.All => "Every SkillsJar listed on https://www.skillsjars.com (the latest version of each) is served"
        case McpSelection.Only(gavs) => s"The SkillsJars this URL's `skill` parameters name (${gavs.mkString(", ")}) are served"
      Some:
        if ctx.extensionCapabilities.contains(McpSkills.Id) then s"$served through the MCP Skills extension."
        else
          s"$served as resources: " +
            "`resources/list` lists each skill's `SKILL.md`, and `resources/read` reads it and the files it refers to."

  val server: McpServer[Env] =
    McpServer("skillsjars", "1.0.0")
      .instructions(instructions)
      .withExtensions(McpSkills.withDirectory(source, directory))
      .resourceSource(resources)

  /**
   * The server's routes, each request served with the selection its `skill` parameters make
   * ([[McpSelection.current]]); one that names no listed SkillsJar is a 400.
   */
  val routes: Routes[Env, Response] =
    server.statelessRoutes.transform: handler =>
      Handler.scoped[Env]:
        Handler.fromFunctionZIO[Request]: request =>
          val values = request.url.queryParams.getAll("skill")
          val selection =
            if values.isEmpty then ZIO.succeed(McpSelection.All)
            else
              catalog.foldZIO(
                _ => ZIO.fail(Response.text("SkillsJars could not be fetched from Maven Central").status(Status.ServiceUnavailable)),
                skillsJars => ZIO.fromEither(McpSelection.resolve(values, skillsJars)).mapError(e => Response.text(e.message).status(Status.BadRequest)),
              )
          selection.flatMap(McpSelection.current.locally(_)(handler(request))).merge

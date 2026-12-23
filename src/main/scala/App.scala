import Models.*
import com.jamesward.zio_mavencentral.MavenCentral
import com.jamesward.zio_mavencentral.MavenCentral.MavenCentralRepo
import zio.*
import zio.direct.*
import zio.http.*

object App extends ZIOAppDefault:

  // JSON logs at INFO, inherited by every fiber the server forks (AppLogging)
  override val bootstrap: ZLayer[ZIOAppArgs, Any, Any] = AppLogging.json

  private def searchHandler(maybeQuery: Option[String], maybeBuildTool: Option[BuildTool]): ZIO[SkillsJarCache, SkillsJarService.ServiceError, Endpoints.SearchResults] =
    val query = maybeQuery.filter(_.nonEmpty)
    // Maven is the UI's default build tool selection.
    val buildTool = maybeBuildTool.getOrElse(BuildTool.Maven)
    query.fold(SkillsJarService.list)(SkillsJarService.search)
      .map(Endpoints.SearchResults(query, _, buildTool))
      .tapErrorCause(cause => ZIO.logErrorCause(s"search failed q=$query", cause))

  private def latestHandler(groupId: MavenCentral.GroupId, artifactId: MavenCentral.ArtifactId): ZIO[SkillsJarCache, SkillsJarService.ServiceError | SkillsJarService.NotFound, Endpoints.LatestVersion] =
    SkillsJarService.latest(groupId, artifactId)
      .map(Endpoints.LatestVersion(groupId, artifactId, _))
      .tapErrorCause: cause =>
        cause.failureOption match
          case Some(_: SkillsJarService.NotFound) => ZIO.logWarning(s"latest not found $groupId:$artifactId")
          case _ => ZIO.logErrorCause(s"latest failed $groupId:$artifactId", cause)

  /**
   * Whether a browser sent the request from another site's page: such a page could make every
   * visitor start deploys. Clients other than browsers (curl, CI) send neither header and pass.
   */
  def crossSite(request: Request): Boolean =
    val fetchSite = request.headers.get("Sec-Fetch-Site").map(_.toLowerCase)
    val originHost = request.headers.get(Header.Origin.name).flatMap(o => scala.util.Try(java.net.URI(o).getAuthority).toOption).map(Option(_))
    val host = request.headers.get(Header.Host.name)
    fetchSite.contains("cross-site") || originHost.exists(origin => origin.isEmpty || origin != host)

  private def deployHandler[A : Tag](request: Request): ZIO[DeployJobs & Deployer[A] & A & Client & MavenCentralRepo & HerokuInference, Nothing, Response] =
    defer:
      ZIO.fail("Deploys can't be started from another site").when(crossSite(request)).run
      val deployJobs = ZIO.service[DeployJobs].run
      val formResult = request.body.asURLEncodedForm.mapError(e => s"Invalid form: ${e.getMessage}").run
      val org = ZIO.fromOption(formResult.get("org").flatMap(_.stringValue).map(Org(_)))
        .orElseFail("Missing org parameter").run
      val repo = ZIO.fromOption(formResult.get("repo").flatMap(_.stringValue).map(Repo(_)))
        .orElseFail("Missing repo parameter").run
      val target = ZIO.fromEither(Versions.DeployTarget.parse(formResult.get("version").flatMap(_.stringValue), formResult.get("tag").flatMap(_.stringValue)))
        .mapError(DeployError(org, repo, _)).run
      val version = deployJobs.start[A](org, repo, target).run
      deployJobs.get(org, repo, version).run match
        case Some(DeployJobStatus.Done(results)) =>
          Response.html(UI.deployDone(results))
        case Some(DeployJobStatus.Failed(error)) =>
          Response.html(UI.deployJobError(error))
        case _ =>
          Response.seeOther(zio.http.URL(Path.root / "deploy" / org.toString / repo.toString / version.toString))
    .catchAll:
      case error: DeployError => ZIO.succeed(Response.html(UI.deployError(error)))
      case reason: String => ZIO.succeed(Response.html(UI.formError(reason)))

  private def deployStatusHandler(org: String, repo: String, version: String): ZIO[DeployJobs, Nothing, Response] =
    defer:
      val deployJobs = ZIO.service[DeployJobs].run
      deployJobs.get(Org(org), Repo(repo), MavenCentral.Version(version)).run match
        case Some(DeployJobStatus.Running) =>
          Response.html(UI.deployInProgress(org, repo))
        case Some(DeployJobStatus.Done(results)) =>
          Response.html(UI.deployDone(results))
        case Some(DeployJobStatus.Failed(error)) =>
          Response.html(UI.deployJobError(error))
        case None =>
          Response.html(UI.deployNotFound(org, repo, version))

  // The pages load only their own stylesheet and script (no inline script or style), so the policy
  // allows nothing else. `/` and the error bodies vary by Accept (HTML, markdown or JSON).
  val securityHeaders: Middleware[Any] =
    Middleware.addHeaders(Headers(
      Header.Custom("Content-Security-Policy", "default-src 'self'; img-src 'self' data:; object-src 'none'; base-uri 'none'; form-action 'self'; frame-ancestors 'none'"),
      Header.Custom("X-Content-Type-Options", "nosniff"),
      Header.Custom("X-Frame-Options", "DENY"),
      Header.Custom("Referrer-Policy", "strict-origin-when-cross-origin"),
      Header.Custom("Vary", "Accept"),
    ))

  def appRoutes[A : Tag]: Routes[DeployJobs & Deployer[A] & A & SkillsJarCache & PluginVersions.Latest & Client & MavenCentralRepo & HerokuInference, Nothing] =
    val routes = Routes(
      Endpoints.search.implement(searchHandler),
      Endpoints.latest.implement(latestHandler),
      Method.GET / "setup" -> handler(PluginVersions.get.map(versions => Markdown.response(Markdown.setup(versions)))),
      Method.GET / "docs" -> handler(PluginVersions.get.map(versions => Response.html(UI.docs(versions)))),
      Method.GET / "favicon.ico" -> Handler.fromResource("public/favicon.ico").orDie,
      Method.GET / "favicon.png" -> Handler.fromResource("public/favicon.png").orDie,
      Method.POST / "deploy" -> Handler.fromFunctionZIO[Request]: request =>
        deployHandler[A](request)
      ,
      Method.GET / "deploy" / string("org") / string("repo") / string("version") -> handler: (org: String, repo: String, version: String, _: Request) =>
        deployStatusHandler(org, repo, version)
      ,
    ) ++
      // the pages' stylesheet and script (the resources `skillsjars/skillsjars.css` and `skillsjars/skillsjars.js`)
      (Routes.serveResources(Path.empty / "static", "skillsjars") @@ Middleware.addHeader(Header.CacheControl.NoCache))
    routes @@ securityHeaders

  private val serverLayer =
    ZLayer.fromZIO:
      ZIO.systemWith(_.env("PORT")).map: maybePort =>
        maybePort.flatMap(_.toIntOption).fold(Server.default)(Server.defaultWithPort)
    .flatten

  private val loggingClient: ZLayer[Any, Throwable, Client] =
    Client.default.map(env => ZEnvironment(env.get[Client] @@ ZClientAspect.requestLogging()))

  def run =
    Server.serve(SkillsJarsGuard(appRoutes[MavenCentral.Deploy.Sonatype] ++ (SkillsMcp.routes @@ securityHeaders))).provide(
      SkillsJarsGuard.layer,
      serverLayer,
      loggingClient,
      MavenCentral.Deploy.Sonatype.Live,
      MavenCentral.MavenCentralRepo.live,
      Deployer.live,
      SkillsJarService.cacheLayer,
      JarFetcher.live,
      SkillsMcp.layer,
      PluginVersions.live,
      DeployJobs.live,
      HerokuInference.live,
    )

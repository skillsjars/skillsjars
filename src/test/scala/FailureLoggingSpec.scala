import Models.*
import com.jamesward.zio_mavencentral.MavenCentral
import com.jamesward.zio_mavencentral.MavenCentral.MavenCentralRepo
import zio.*
import zio.http.*
import zio.test.*

/** heroku-ops alerts on `ERROR` (and `FATAL`) lines: what needs a fix must be one, and nothing else. */
object FailureLoggingSpec extends ZIOSpecDefault:

  private given CanEqual[LogLevel, LogLevel] = CanEqual.derived
  private given CanEqual[Status, Status] = CanEqual.derived

  private val problems: UIO[Chunk[ZTestLogger.LogEntry]] = ZTestLogger.logOutput.map(_.filter(_.logLevel >= LogLevel.Warning))

  private val org = Org("someone")
  private val repo = Repo("skills")

  /** An inference add-on that answers `status` and `body`. */
  private def inference(status: Status, body: String): ZIO[Scope, Throwable, Exit[Throwable, HerokuInference.MessageResponse]] =
    for
      server <- Server.defaultWith(_.onAnyOpenPort).build
      port <- Server.install(Handler.fromResponse(Response(status, body = Body.fromString(body))).toRoutes).provideEnvironment(server)
      live  = HerokuInference.Live(URL.decode(s"http://localhost:$port").toOption.get, "key", "a-model")
      exit <- live.req("instructions", "the author's file").provideSome[Scope](Client.default).exit
    yield exit

  /** A Maven Central that doesn't answer, or has nothing. */
  private def brokenRepo(failure: Throwable): ULayer[MavenCentralRepo] =
    ZLayer.succeed:
      new MavenCentralRepo:
        def request(path: Path, method: Method, headers: Headers, content: Body, kind: MavenCentral.RequestKind) = ZIO.fail(failure)
        def streaming(path: Path, method: Method, headers: Headers, kind: MavenCentral.RequestKind) = ZIO.fail(failure)
        def list(path: Path, timeout: Duration) = ZIO.fail(failure)
        def rateLimited = ZIO.succeed(0L)

  def spec = suite("FailureLoggingSpec")(
    test("a route's defect is one ERROR with its cause, the request id and the client"):
      val defect = IllegalStateException("bug")
      ZIO.scoped:
        for
          guard    <- SkillsJarsGuard.make()
          routes    = SkillsJarsGuard(Routes(Method.GET / "docs" -> handler(ZIO.die(defect).as(Response.ok)))).provideEnvironment(ZEnvironment(guard))
          request   = Request.get(URL(Path.root / "docs")).addHeader("X-Request-ID", "abc123").addHeader("X-Forwarded-For", "10.0.0.5")
          response <- routes.runZIO(request)
          errors   <- problems
        yield assertTrue(
          response.status == Status.InternalServerError,
          errors.map(_.logLevel) == Chunk(LogLevel.Error),
          errors.forall(_.cause.dieOption.contains(defect)),
          errors.forall(_.annotations.get("request_id").contains("abc123")),
          errors.forall(_.annotations.contains("client_ip")),
        )
    ,
    test("a deploy that dies before it has a version is an ERROR, and answers instead of hanging"):
      val defect = IllegalStateException("bug")
      for
        jobs   <- DeployJobs.make()
        error  <- jobs.inBackground(org, repo)(_ => ZIO.die(defect)).flip.timeout(10.seconds)
        logged <- problems
      yield assertTrue(
        error.contains(DeployError(org, repo, RepoErrorKind.Unexpected)),
        logged.map(_.logLevel) == Chunk(LogLevel.Error),
        logged.forall(_.cause.dieOption.contains(defect)),
      )
    ,
    test("a refused inference key or model is FATAL, without the answer's text"):
      for
        exit   <- inference(Status.Unauthorized, "no such key")
        logged <- problems
        fatal   = logged.filter(_.logLevel == LogLevel.Fatal)
      yield assertTrue(exit.isFailure, fatal.size == 1, fatal.forall(e => e.message().contains("401") && !e.message().contains("no such key")), !logged.exists(_.logLevel == LogLevel.Error))
    ,
    test("an inference answer that can't be read is an ERROR without its text"):
      for
        exit   <- inference(Status.Ok, "attacker text")
        logged <- problems
      yield assertTrue(exit.isFailure, logged.map(_.logLevel) == Chunk(LogLevel.Error), logged.forall(e => !(e.message() + e.cause.prettyPrint).contains("attacker")))
    ,
    test("a busy inference add-on is only a WARN"):
      for
        exit   <- inference(Status.TooManyRequests, "busy")
        logged <- problems
      yield assertTrue(exit.isFailure, logged.map(_.logLevel) == Chunk(LogLevel.Warning), logged.exists(_.message().contains("TooManyRequests")))
    ,
    test("a publish Sonatype refuses is an ERROR without Sonatype's text; a timeout is only a WARN"):
      for
        _       <- Deployer.logPublishFailure("a.zip", IllegalStateException("Sonatype request failed Unauthorized(401) : the body"))
        refused <- problems
        _       <- Deployer.logPublishFailure("b.zip", java.io.IOException("Connection reset"))
        _       <- Deployer.logPublishFailure("b.zip", IllegalStateException("Sonatype request failed BadGateway(502) : the body"))
        all     <- problems
        errors   = refused.filter(_.logLevel == LogLevel.Error)
      yield assertTrue(errors.size == 1, !errors.exists(_.message().contains("the body")), all.drop(refused.size).map(_.logLevel) == Chunk(LogLevel.Warning, LogLevel.Warning))
    ,
    test("when Maven Central doesn't answer, listing fails, isn't cached, and is a WARN"):
      (for
        first  <- SkillsJarService.list.exit
        logged <- problems
        second <- SkillsJarService.list.exit
        after  <- problems
      yield assertTrue(
        first.isFailure,
        second.isFailure,
        logged.nonEmpty,
        logged.forall(_.logLevel == LogLevel.Warning),
        after.size > logged.size,
      )).provide(SkillsJarService.cacheLayer, Client.default, brokenRepo(java.io.IOException("Connection reset")))
    ,
    test("an unexpected failure listing SkillsJars is an ERROR with its cause"):
      val bug = NullPointerException("bug")
      (for
        exit   <- SkillsJarService.list.exit
        logged <- problems
      yield assertTrue(exit.isFailure, logged.exists(e => e.logLevel == LogLevel.Error && e.cause.failureOption.contains(bug))))
        .provide(SkillsJarService.cacheLayer, Client.default, brokenRepo(bug))
    ,
    test("a repository that doesn't exist logs no problem; a failed clone is a WARN, and a full disk here an ERROR"):
      def levels(messages: String*) =
        val failure = messages.foldRight(null: Throwable)((message, cause) => RuntimeException(message, cause))
        for
          before <- problems
          _      <- GitService.logCheckoutFailure(org, repo, failure)
          after  <- problems
        yield after.drop(before.size).map(_.logLevel)
      for
        missing <- levels("https://github.com/someone/skills.git: Authentication is required but no CredentialsProvider has been registered")
        broken  <- levels("clone failed", "Connection reset")
        full    <- levels("clone failed", "No space left on device")
      yield assertTrue(missing.isEmpty, broken == Chunk(LogLevel.Warning), full == Chunk(LogLevel.Warning, LogLevel.Error))
    ,
    test("a refused GITHUB_TOKEN is an ERROR, GitHub's rate limit a WARN, and no license neither"):
      for
        none    <- GitService.gitHubLicenses(org, repo, 404, "")
        quiet   <- problems
        _       <- GitService.gitHubLicenses(org, repo, 403, "")
        _       <- GitService.gitHubLicenses(org, repo, 401, "")
        found   <- GitService.gitHubLicenses(org, repo, 200, """{"license":{"spdx_id":"MIT"}}""")
        logged  <- problems
      yield assertTrue(none.isEmpty, quiet.isEmpty, found.map(_.name) == List("MIT License"), logged.map(_.logLevel) == Chunk(LogLevel.Warning, LogLevel.Error))
    ,
  ) @@ TestAspect.withLiveClock @@ TestAspect.timeout(1.minute)

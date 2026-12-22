import com.jamesward.zio_http_guard.guard.*
import zio.*
import zio.http.*

/**
 * skillsjars.com's configuration of zio-http-guard, applied outermost to every route.
 *
 * - `new-key` limits each client to `GUARD_DEPLOY_NEW_KEYS_PER_CLIENT` (default 5) deploys per
 *   `GUARD_DEPLOY_NEW_KEYS_WINDOW` (default 10m) and answers the rest with `429`, without blocking
 *   its other requests. Every `POST /deploy` clones a repo, scans it with a paid model and may
 *   publish to Maven Central; `DeployJobs` also bounds how many run at once across all clients.
 * - `probe-shape` answers scanner paths (`.env`, `.php`, `wp-admin`, …; `Probe.suspectPath`) with
 *   a `404` and flags the client for `GUARD_FLAG_FOR`.
 * - `client-hints` blocks requests whose Chrome client hints contradict their User-Agent.
 *
 * Thresholds, actions and the mode are `GUARD_*` config vars (zio-http-guard's README).
 */
object SkillsJarsGuard:

  private given CanEqual[Method, Method] = CanEqual.derived

  val deploySettings: NewKeyPerClient.Settings = NewKeyPerClient.Settings(perClient = 5, window = 10.minutes)

  private def isDeploy(request: Request): Boolean =
    request.method == Method.POST && request.path.segments.toList == List("deploy")

  // MCP clients' OAuth discovery tries `.well-known` under the endpoint too
  // (`/mcp/.well-known/oauth-protected-resource`), which `Probe.suspectPath` allows only as the first
  // segment: judge the path without its `.well-known` segments, so an MCP client isn't flagged.
  private def isProbe(path: Path): Boolean =
    Probe.suspectPath(path.segments.filterNot(_ == ".well-known").foldLeft(Path.root)(_ / _))

  def make(deploys: NewKeyPerClient.Settings = deploySettings): ZIO[Scope, Config.Error, Guard] =
    for
      config   <- ZIO.config(GuardConfig.config())
      settings <- ZIO.config(NewKeyPerClient.settings("GUARD_DEPLOY", deploys))
      // every deploy counts: the budget is of requests, not of distinct repos
      perDeploy <- NewKeyPerClient.make(settings, request => Option.when(isDeploy(request))(()), _ => ZIO.succeed(true))
      guard    <- Guard.make(config, Chunk(Probe.path(isProbe), perDeploy, ClientHints.detector))
    yield guard

  val layer: ZLayer[Any, Config.Error, Guard] = ZLayer.scoped(make())

  // A request no route matches gets the 404 of a route of its own, so the guard judges it too: a
  // running server joins the routes to its own empty `Routes` (zio-http 3.12's `NettyDriver.addApp`,
  // `oldApp ++ newApp`), which keeps that one's unmatched-path handler and drops the middleware's, so
  // without this a probe of a path no route serves (`/.env`) was never judged or flagged.
  private val unmatched: Routes[Any, Nothing] = Routes(RoutePattern.any -> Handler.notFound)

  /**
   * `routes` (and every unmatched path) behind the guard, with the request logger (and what identifies a client) inside it and
   * the request id outside it, so the request-served line carries `request_id` and the guard's
   * annotations.
   */
  def apply[Env, Err](routes: Routes[Env, Err]): Routes[Env & Guard, Err] =
    (routes ++ unmatched) @@ Middleware.requestLogging(loggedRequestHeaders = ClientId.identifyingHeaders) @@ AppLogging.requestId @@ Guard.fromEnvironment

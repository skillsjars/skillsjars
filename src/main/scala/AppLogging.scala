import zio.*
import zio.http.*
import zio.logging.{ConsoleLoggerConfig, LogFilter, LogFormat, consoleJsonLogger}
import zio.logging.slf4j.bridge.Slf4jBridge

/**
 * Production logging (zen-of-projects "Production Servers"): one JSON object per line on stdout,
 * at an INFO floor, with every log annotation (`request_id`, the guard's `client_ip`, …) a
 * top-level field and a stack trace in `cause` (its newlines escaped, so Heroku's router keeps it
 * one event). Java libraries (Netty, jgit) log through the SLF4J bridge in the same format.
 * Installed as `App`'s `bootstrap`, so fibers the server forks inherit it. The reference is
 * javadoccentral's `AppLogging`.
 */
object AppLogging:

  val format: LogFormat =
    import LogFormat.*
    label("timestamp", timestamp) |-|
      label("level", level) |-|
      label("thread", fiberId) |-|
      label("message", quoted(line)) +
      (space + label("cause", cause)).filter(LogFilter.causeNonEmpty) +
      annotations

  val json: ZLayer[Any, Nothing, Unit] =
    Runtime.removeDefaultLoggers >>>
      consoleJsonLogger(ConsoleLoggerConfig(format, LogFilter.LogLevelByNameConfig(LogLevel.Info, Map.empty))) >>>
      Slf4jBridge.init(LogFilter.logLevelByName[Any](LogLevel.Info))

  /**
   * Heroku's router puts a request id in `X-Request-ID` and logs it as `request_id`; every entry
   * made while the request is handled carries it too, so they join. A request without it gets none.
   */
  val requestId: Middleware[Any] =
    Middleware.logAnnotate((request: Request) =>
      request.headers.get("X-Request-ID").map(LogAnnotation("request_id", _)).toSet)

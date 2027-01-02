import com.jamesward.zio_mavencentral.MavenCentral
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

  /** Trouble elsewhere that passes by itself (rate limits, 5xx, timeouts, lost connections): a `WARN`, as heroku-ops alerts on `ERROR`. */
  def isTransient(t: Throwable): Boolean =
    t match
      case _: MavenCentral.TemporaryServerError => true
      case _: java.io.FileNotFoundException | _: java.nio.file.FileSystemException => false
      // the rest of java.io is the network, except for a full disk, which has no type of its own
      case e: java.io.IOException => !Option(e.getMessage).exists(_.contains("No space left"))
      case _: java.util.concurrent.TimeoutException => true
      case _: io.netty.channel.ChannelException | _: io.netty.handler.codec.PrematureChannelClosureException => true
      // zio-mavencentral reports these two as plain exceptions
      case e: IllegalStateException => Option(e.getMessage).exists(_.matches("(?s)Sonatype request failed \\D*(429|5\\d\\d)\\b.*"))
      case e: RuntimeException => Option(e.getMessage).exists(_.startsWith("Timed out waiting for deployment"))
      case _ => false

  /** Logs a failure with its cause, for causes without text an anonymous deployer wrote. */
  def failure(message: String, t: Throwable): UIO[Unit] =
    if isTransient(t) then ZIO.logWarningCause(message, Cause.fail(t)) else ZIO.logErrorCause(message, Cause.fail(t))

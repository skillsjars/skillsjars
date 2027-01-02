import zio.*
import zio.direct.*
import zio.http.*
import zio.http.Header.Authorization
import zio.schema.*
import zio.schema.annotation.*

trait HerokuInference:
  /** One chat completion: `system` is the instructions, `user` the content they apply to. */
  def req(system: String, user: String): ZIO[Client & Scope, Throwable, HerokuInference.MessageResponse]

object HerokuInference:
  private val timeout = 2.minutes

  // a refused key or a model the add-on doesn't have: no scan passes until someone fixes it
  private val refusals = Set(401, 403, 404)

  case class Message(role: String = "user", content: String) derives Schema

  case class InferenceRequest(model: String, messages: List[Message]) derives Schema

  case class MessageChoice(
                            index: Int,
                            message: Message,
                            @fieldName("finish_reason") finishReason: String
                          ) derives Schema

  case class MessageUsage(
                           @fieldName("prompt_tokens") promptTokens: Int,
                           @fieldName("completion_tokens") completionTokens: Int,
                           @fieldName("total_tokens") totalTokens: Int
                         ) derives Schema

  case class MessageResponse(
                              id: String,
                              `object`: String,
                              created: Int,
                              model: String,
                              choices: List[MessageChoice],
                              usage: MessageUsage
                            ) derives Schema

  /**
   * The model the security scan uses, from the app's own `SECURITY_SCAN_MODEL` or else this. Not the
   * add-on's `INFERENCE_MODEL_ID`: the add-on owns that var and, on the Standard plan, sets it to
   * `standard` (not a model) every time it updates its config, undoing any change.
   */
  val defaultModel = "claude-sonnet-5-5"

  /** An entry of the add-on's `/available-models`. */
  case class AvailableModel(
    @fieldName("model_id") modelId: String,
    @fieldName("type") types: List[String],
    state: String,
  ) derives Schema

  /** Why `model` can't do the scan's chat completions, given the add-on's `available` models. */
  def unavailable(model: String, available: List[AvailableModel]): Option[String] =
    available.find(_.modelId == model) match
      case None => Some(s"$model isn't a model the inference add-on offers (it offers ${available.map(_.modelId).sorted.mkString(", ")})")
      case Some(m) if !m.types.contains("text-to-text") => Some(s"$model isn't a chat (text-to-text) model")
      case Some(m) if m.state != "active" => Some(s"$model is ${m.state}, not active")
      case Some(_) => None

  case class Live(url: URL, inferenceKey: String, model: String) extends HerokuInference:
    private def authorized: URIO[Client, Client] =
      ZIO.serviceWith[Client](_.addHeader(Authorization.Bearer(token = inferenceKey)).url(url))

    def req(system: String, user: String): ZIO[Client & Scope, Throwable, MessageResponse] =
      defer:
          val client = authorized.run
          val inferenceRequest = InferenceRequest(model, List(Message("system", system), Message("user", user)))
          val resp = client.post("/v1/chat/completions")(Body.json(inferenceRequest))
            .timeoutFail(java.util.concurrent.TimeoutException(s"Inference request timed out after $timeout"))(timeout)
            .tapError(logFailure).run
          if !resp.status.isSuccess then
            // the prompt is a file an anonymous deployer wrote, so it isn't logged, and an error an
            // attacker can cause (a file over the model's context) is a warning
            ZIO.logFatal(s"Security scans fail: the inference add-on answers ${resp.status.code} for model $model")
              .when(refusals.contains(resp.status.code)).run
            val errorBody = resp.body.asString.map(_.take(1000)).run
            ZIO.logWarning(s"Inference request failed: status ${resp.status}, prompt ${user.length} chars: $errorBody").run
            ZIO.fail(RuntimeException(s"Inference request failed with status ${resp.status}: $errorBody")).run
          else
            resp.body.asJson[MessageResponse].tapError(logFailure).run

    /** Only the exception's class: its message can quote the answer, which is about a file an anonymous deployer wrote. */
    private def logFailure(e: Throwable): UIO[Unit] =
      val message = s"Inference request to model $model failed: ${e.getClass.getName}"
      if AppLogging.isTransient(e) then ZIO.logWarning(message) else ZIO.logError(message)

    /** Logs a FATAL when the add-on doesn't offer `model` for chat, as every scan would then fail. */
    def checkModel: URIO[Client, Unit] =
      ZIO.scoped:
        for
          client    <- authorized
          resp      <- client.get("/available-models").timeoutFail(RuntimeException("timed out"))(30.seconds)
          available <- if resp.status.isSuccess then resp.body.asJson[List[AvailableModel]]
                       else
                         ZIO.logFatal(s"Security scans will fail: the inference add-on answers ${resp.status.code}. Check INFERENCE_KEY.")
                           .when(resp.status.code == 401 || resp.status.code == 403) *>
                           ZIO.fail(RuntimeException(s"status ${resp.status}"))
          _         <- unavailable(model, available).fold(ZIO.logInfo(s"Security scan model: $model"))(reason =>
                         ZIO.logFatal(s"Security scans will fail: $reason. Set SECURITY_SCAN_MODEL to one it offers."))
        yield ()
      .catchAllCause(cause => ZIO.logWarningCause(s"Couldn't check the security scan model $model against the inference add-on", cause))

  private def required(system: System, name: String): IO[RuntimeException, String] =
    system.env(name).orDie.map(_.filter(_.nonEmpty)).someOrFail(RuntimeException(s"$name env var not set"))

  /** From the add-on's `INFERENCE_URL` and `INFERENCE_KEY`; checks the model in the background. */
  val live: ZLayer[Client, Throwable, HerokuInference] =
    ZLayer.scoped:
      for
        system <- ZIO.system
        rawUrl <- required(system, "INFERENCE_URL")
        url    <- ZIO.fromEither(URL.decode(rawUrl)).orElseFail(RuntimeException("INFERENCE_URL isn't a URL"))
        key    <- required(system, "INFERENCE_KEY")
        model  <- system.env("SECURITY_SCAN_MODEL").orDie.map(_.filter(_.nonEmpty).getOrElse(defaultModel))
        live    = Live(url, key, model)
        _      <- live.checkModel.forkScoped
      yield live

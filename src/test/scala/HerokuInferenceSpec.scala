import HerokuInference.AvailableModel
import zio.http.Body
import zio.schema.codec.JsonCodec.schemaBasedBinaryCodec
import zio.test.*

object HerokuInferenceSpec extends ZIOSpecDefault:

  private val chat = AvailableModel("claude-sonnet-5-5", List("text-to-text"), "active")

  def spec = suite("HerokuInferenceSpec")(
    test("the scan model must be an active chat model the add-on offers"):
      assertTrue(
        HerokuInference.unavailable("claude-sonnet-5-5", List(chat)).isEmpty,
        HerokuInference.unavailable("standard", List(chat)).exists(_.contains("isn't a model")),
        HerokuInference.unavailable("rerank", List(AvailableModel("rerank", List("text-to-score"), "active"))).exists(_.contains("text-to-text")),
        HerokuInference.unavailable("old", List(AvailableModel("old", List("text-to-text"), "deprecated"))).exists(_.contains("deprecated")),
      )
    ,
    test("the add-on's /available-models decodes"):
      val json = """[{"model_id":"amazon-rerank-1-0","type":["text-to-score"],"regions":["eu","us"],"state":"active"},{"model_id":"claude-fable-5-1","type":["text-to-text"],"regions":["us"],"state":"active","unsupported_inference_params":["temperature","top_p"]}]"""
      Body.fromString(json).asJson[List[AvailableModel]].map: models =>
        assertTrue(models.map(_.modelId) == List("amazon-rerank-1-0", "claude-fable-5-1"))
    ,
  )

import com.jamesward.zio_mavencentral.MavenCentral
import zio.*
import zio.direct.*
import zio.http.*
import zio.test.*
import Models.*

object DeployHandlerSpec extends ZIOSpecDefault:

  def spec = suite("DeployHandlerSpec")(
    test("deployHandler should parse form body instead of query params"):
      val body = Body.fromURLEncodedForm(Form(FormField.textField("org", "myorg"), FormField.textField("repo", "myrepo")))
      val request = Request.post(URL.decode("/deploy").toOption.get, body)

      defer:
        val routes = App.appRoutes[Any].sandbox
        val response = routes.runZIO(request).run
        val bodyString = response.body.asString.run
        // Repo doesn't exist, so we get an error — but NOT about missing params
        assertTrue(
          !bodyString.contains("Missing org parameter"),
          !bodyString.contains("Missing repo parameter"),
        )
    .provide(MockDeployer.layer, SkillsJarService.cacheLayer, Client.default, Scope.default, DeployJobs.live, HerokuInferenceFake.layer, MavenCentral.MavenCentralRepo.live, PluginVersions.fixed(PluginVersions.fallback))
    ,
    test("deploy of existing artifacts shows duplicate versions"):
      val body = Body.fromURLEncodedForm(Form(
        FormField.textField("org", "anthropics"),
        FormField.textField("repo", "skills"),
        FormField.textField("version", "2026_02_25-3d59511"),
      ))
      val request = Request.post(URL.decode("/deploy").toOption.get, body)

      defer:
        val routes = App.appRoutes[Any].sandbox
        val response = routes.runZIO(request).run
        val location = response.header(Header.Location).get.url.encode

        val bodyString = ZIO.iterate("")(body => body.isEmpty || body.contains("Deploying..."))(
          _ => routes.runZIO(Request.get(URL.decode(location).toOption.get)).flatMap(_.body.asString).delay(500.millis)
        ).run

        assertTrue(
          bodyString.contains("Already published"),
          bodyString.contains("algorithmic-art"),
        )
    .provide(MockDeployer.layerWithCheck, SkillsJarService.cacheLayer, Client.default, Scope.default, DeployJobs.live, HerokuInferenceFake.layer, MavenCentral.MavenCentralRepo.live, PluginVersions.fixed(PluginVersions.fallback))
    ,
    test("the page of a deploy with no job redeploys that version: a release from its tag, a dated one from its commit"):
      val routes = App.appRoutes[Any].sandbox
      def page(version: String) = routes.runZIO(Request.get(URL.decode(s"/deploy/anomalyco/blood/$version").toOption.get)).flatMap(_.body.asString)
      for
        release <- page("0.0.20")
        dated   <- page("2026_12_23-6eb1b59")
        neither <- page("not-a-version")
      yield assertTrue(
          release.contains("""name="tag" value="0.0.20""""),
          !release.contains("""name="version""""),
          dated.contains("""name="version" value="2026_12_23-6eb1b59""""),
          !dated.contains("""name="tag""""),
          !neither.contains("""action="/deploy""""),
        )
    .provide(MockDeployer.layer, SkillsJarService.cacheLayer, Client.default, Scope.default, DeployJobs.live, HerokuInferenceFake.layer, MavenCentral.MavenCentralRepo.live, PluginVersions.fixed(PluginVersions.fallback))
  ) @@ TestAspect.withLiveClock

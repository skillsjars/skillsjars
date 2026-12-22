import com.jamesward.zio_mavencentral.MavenCentral
import zio.*
import zio.cache.*
import zio.direct.*
import zio.http.*
import zio.test.*
import Models.*

object EndpointsSpec extends ZIOSpecDefault:

  private val sampleJar =
    SkillsJar(
      groupId = Models.groupId,
      artifactId = MavenCentral.ArtifactId("myorg__myrepo__myskill"),
      versions = Seq(MavenCentral.Version("2026_02_13-1af0a2e"), MavenCentral.Version("2026_01_01-0000000")),
      name = "My Skill",
      description = "Does a useful thing",
      securityScanned = true,
      allowedTools = Map("Bash" -> "git status"),
    )

  private val otherJar =
    sampleJar.copy(artifactId = MavenCentral.ArtifactId("other__repo__thing"), name = "Other", description = "Unrelated")

  private def cacheLayer(lookup: IO[SkillsJarService.ServiceError, Seq[SkillsJar]]): ULayer[SkillsJarCache] =
    ZLayer.fromZIO:
      Cache
        .makeWith(1, Lookup((_: String) => lookup)):
          case Exit.Success(_) => Duration.Infinity
          case Exit.Failure(_) => Duration.Zero
        .map(SkillsJarCache(_))

  private val fakeCacheLayer = cacheLayer(ZIO.succeed(Seq(sampleJar, otherJar)))

  private val failingCacheLayer = cacheLayer(ZIO.fail(SkillsJarService.ServiceError.FetchFailed("boom")))

  private def get(path: String, accept: Option[String]) =
    val request = Request.get(URL.decode(path).toOption.get)
    defer:
      val routes = App.appRoutes[Any].sandbox
      val response = routes.runZIO(accept.fold(request)(request.addHeader("accept", _))).run
      val body = response.body.asString.run
      (response, body)

  private def panelTag(html: String, tool: String): Option[String] =
    s"""<div[^>]*id="build-tool-panel-$tool"[^>]*>""".r.findFirstIn(html)

  private def contentType(response: Response): Option[String] =
    response.headers.rawHeader("content-type")

  def spec = suite("EndpointsSpec")(
    suite("search")(
      test("Accept: application/json returns matching SkillsJars as JSON"):
        defer:
          val (response, body) = get("/?q=useful", Some("application/json")).run
          assertTrue(
            response.status.code == 200,
            contentType(response).exists(_.contains("application/json")),
            body.contains(""""query":"useful""""),
            body.contains(""""artifactId":"myorg__myrepo__myskill""""),
            body.contains(""""versions":["2026_02_13-1af0a2e","2026_01_01-0000000"]"""),
            body.contains(""""allowedTools":{"Bash":"git status"}"""),
            !body.contains("other__repo__thing"),
          )
      ,
      test("JSON without a query lists all SkillsJars"):
        defer:
          val (_, body) = get("/", Some("application/json")).run
          assertTrue(
            body.contains("myorg__myrepo__myskill"),
            body.contains("other__repo__thing"),
          )
      ,
      test("a browser Accept header gets HTML"):
        defer:
          val (response, body) = get("/?q=useful&bt=gradle", Some("text/html,application/xhtml+xml,application/xml;q=0.9,*/*;q=0.8")).run
          assertTrue(
            contentType(response).exists(_.contains("text/html")),
            body.startsWith("<!DOCTYPE html>"),
            body.contains("My Skill"),
            body.contains("runtimeOnly("),
          )
      ,
      test("the HTML page and docs offer build-driven and MCP setup, with a tab per agent in order"):
        defer:
          val (_, index) = get("/", Some("text/html")).run
          val (_, docs) = get("/docs", Some("text/html")).run
          val agents = List("Claude Code", "Codex", "Cursor", "GitHub Copilot", "Gemini CLI", "Kiro", "Devin Desktop", "OpenCode", "Cline")
          val positions = agents.map(agent => index.indexOf(s">$agent</button>"))
          assertTrue(
            index.contains("Option 1: Build-driven"),
            index.contains("Option 2: MCP"),
            positions.forall(_ >= 0),
            positions == positions.sorted,
            index.contains(s"claude mcp add --transport http skillsjars ${UI.mcpUrl}"),
            docs.contains("Skills over MCP"),
            docs.contains(s"kiro-cli mcp add --name skillsjars --url ${UI.mcpUrl}"),
          )
      ,
      test("the docs explain the sbt plugin"):
        defer:
          val (_, docs) = get("/docs", Some("text/html")).run
          assertTrue(
            docs.contains(s"addSbtPlugin(&quot;com.skillsjars&quot; % &quot;skillsjars-sbt-plugin&quot; % &quot;${PluginVersions.fallback.sbt}&quot;)"),
            docs.contains("skillsJarsOutputDir"),
            docs.contains("sbt extractSkillsJars"),
          )
      ,
      test("the docs put each build tool in a tab, Maven first and selected"):
        defer:
          val (_, docs) = get("/docs", Some("text/html")).run
          val positions = List("Maven", "Gradle", "sbt", "No build (sjm)").map(tool => docs.indexOf(s">$tool</button>"))
          assertTrue(
            positions.forall(_ >= 0),
            positions == positions.sorted,
            panelTag(docs, "maven").exists(!_.contains("hidden")),
            panelTag(docs, "gradle").exists(_.contains("hidden")),
            panelTag(docs, "sbt").exists(_.contains("hidden")),
            panelTag(docs, "sjm").exists(_.contains("hidden")),
            docs.contains("sjm --dir .kiro/skills install anthropics__skills__pdf"),
          )
      ,
      test("pages link the compiled stylesheet and the client's script, with no inline script"):
        defer:
          val (_, index) = get("/", Some("text/html")).run
          val (_, docs) = get("/docs", Some("text/html")).run
          val (css, cssBody) = get("/static/skillsjars.css", None).run
          val (js, jsBody) = get("/static/skillsjars.js", None).run
          assertTrue(
            List(index, docs).forall(page =>
              page.contains("""<link rel="stylesheet" href="/static/skillsjars.css"/>""") &&
                page.contains("""<script src="/static/skillsjars.js" defer></script>""") &&
                !page.contains("<script>") && !page.contains("onclick=")
            ),
            index.contains("""data-copy="snippet-myorg__myrepo__myskill""""),
            index.contains("""data-artifact-id="myorg__myrepo__myskill""""),
            css.status.code == 200,
            contentType(css).exists(_.contains("text/css")),
            cssBody.contains(".bg-gray-50"),
            cssBody.contains(".animate-spin"),
            js.status.code == 200,
            jsBody.contains("data-tab-group"),
          )
      ,
      // zio-http's Endpoint default when the header is absent; browsers and curl always send one.
      test("no Accept header gets JSON"):
        defer:
          val (response, _) = get("/", None).run
          assertTrue(contentType(response).exists(_.contains("application/json")))
      ,
      test("Accept: */* defaults to HTML"):
        defer:
          val (response, _) = get("/", Some("*/*")).run
          assertTrue(contentType(response).exists(_.contains("text/html")))
      ,
      test("an invalid build tool is a 400 with a JSON error"):
        defer:
          val (response, body) = get("/?bt=ant", Some("application/json")).run
          assertTrue(
            response.status.code == 400,
            contentType(response).exists(_.contains("application/json")),
            body == """{"error":"Invalid build tool: ant"}""",
          )
      ,
      test("an invalid build tool is a 400 error page for browsers"):
        defer:
          val (response, body) = get("/?bt=ant", Some("text/html")).run
          assertTrue(
            response.status.code == 400,
            contentType(response).exists(_.contains("text/html")),
            body.contains("Invalid build tool: ant"),
            !body.contains("DecodeError"),
          )
      ,
    ).provide(fakeCacheLayer, MockDeployer.layer, Client.default, Scope.default, DeployJobs.live, HerokuInferenceFake.layer, MavenCentral.MavenCentralRepo.live, PluginVersions.fixed(PluginVersions.fallback)),
    suite("search failure")(
      test("JSON clients get a 502 with a JSON error"):
        defer:
          val (response, body) = get("/", Some("application/json")).run
          assertTrue(
            response.status.code == 502,
            contentType(response).exists(_.contains("application/json")),
            body == """{"error":"Failed to fetch SkillsJars from Maven Central"}""",
          )
      ,
      test("HTML clients get the error page"):
        defer:
          val (response, body) = get("/", Some("text/html")).run
          assertTrue(
            response.status.code == 502,
            body.contains("Failed to fetch SkillsJars"),
          )
      ,
    ).provide(failingCacheLayer, MockDeployer.layer, Client.default, Scope.default, DeployJobs.live, HerokuInferenceFake.layer, MavenCentral.MavenCentralRepo.live, PluginVersions.fixed(PluginVersions.fallback)),
    suite("latest")(
      test("returns the latest version as JSON"):
        defer:
          val (response, body) = get("/com.skillsjars/myorg__myrepo__myskill/latest", None).run
          assertTrue(
            response.status.code == 200,
            contentType(response).exists(_.contains("application/json")),
            body == """{"groupId":"com.skillsjars","artifactId":"myorg__myrepo__myskill","version":"2026_02_13-1af0a2e"}""",
          )
      ,
      test("an unknown artifact is a 404 with a JSON error"):
        defer:
          val (response, body) = get("/com.skillsjars/nope/latest", Some("application/json")).run
          assertTrue(
            response.status.code == 404,
            body == """{"error":"No SkillsJar found for com.skillsjars:nope"}""",
          )
      ,
    ).provide(fakeCacheLayer, MockDeployer.layer, Client.default, Scope.default, DeployJobs.live, HerokuInferenceFake.layer, MavenCentral.MavenCentralRepo.live, PluginVersions.fixed(PluginVersions.fallback)),
    suite("latestOf")(
      test("picks the head version of the matching SkillsJar"):
        assertTrue(
          SkillsJarService.latestOf(Seq(sampleJar, otherJar), Models.groupId, sampleJar.artifactId).contains(MavenCentral.Version("2026_02_13-1af0a2e")),
          SkillsJarService.latestOf(Seq(sampleJar), MavenCentral.GroupId("com.other"), sampleJar.artifactId).isEmpty,
          SkillsJarService.latestOf(Seq(sampleJar.copy(versions = Seq.empty)), Models.groupId, sampleJar.artifactId).isEmpty,
        )
    ),
  )

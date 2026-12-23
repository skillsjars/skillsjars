import Models.RepoErrorKind
import Versions.*
import com.jamesward.zio_mavencentral.MavenCentral
import zio.test.*

object VersionsSpec extends ZIOSpecDefault:

  private def versions(vs: String*): Seq[MavenCentral.Version] = vs.map(MavenCentral.Version(_))

  def spec = suite("VersionsSpec")(
    suite("DeployTarget.parse")(
      test("no version or tag is the head"):
        assertTrue(
          DeployTarget.parse(None, None) == Right(DeployTarget.Head),
          DeployTarget.parse(Some(""), Some(" ")) == Right(DeployTarget.Head),
        )
      ,
      test("a dated version is that commit"):
        assertTrue(DeployTarget.parse(Some("2026_02_25-3d59511"), None).exists:
          case DeployTarget.Commit(v) => v.commit == "3d59511"
          case _ => false
        )
      ,
      test("a tag's version is the tag without its v"):
        val tagVersions = List("v0.0.20", "0.0.20", "v1.2.3-rc.1").map: t =>
          DeployTarget.parse(None, Some(t)) match
            case Right(DeployTarget.Tag(tag)) => Some(tag.version.toString)
            case _ => None
        assertTrue(tagVersions == List(Some("0.0.20"), Some("0.0.20"), Some("1.2.3-rc.1")))
      ,
      test("a version and a tag together are refused"):
        assertTrue(DeployTarget.parse(Some("2026_02_25-3d59511"), Some("v1.0.0")) == Left(RepoErrorKind.VersionAndTag))
    ),
    suite("newestFirst")(
      test("releases come before dated versions, each newest first"):
        val sorted = Versions.newestFirst(versions("2026_05_01-aaaaaaa", "0.0.9", "2026_06_01-bbbbbbb", "0.0.20", "0.0.20-rc.1"))
        assertTrue(sorted == versions("0.0.20", "0.0.20-rc.1", "0.0.9", "2026_06_01-bbbbbbb", "2026_05_01-aaaaaaa"))
      ,
      test("dated versions alone are newest date first"):
        assertTrue(Versions.newestFirst(versions("2026_02_06-1ed29a0", "2026_03_01-0000000", "2025_12_31-fffffff")) ==
          versions("2026_03_01-0000000", "2026_02_06-1ed29a0", "2025_12_31-fffffff"))
    ),
  )

import Models.SkillsJar
import com.jamesward.zio_mavencentral.MavenCentral
import com.jamesward.zio_mavencentral.MavenCentral.GroupArtifactVersion
import zio.*
import zio.test.*

import java.nio.file.Path
import java.time.Instant

object McpSelectionSpec extends ZIOSpecDefault:

  private val v1 = MavenCentral.Version("0.0.20")
  private val v0 = MavenCentral.Version("0.0.19")
  private val sj = SkillsJar(MavenCentral.GroupId("com.jamesward"), MavenCentral.ArtifactId("skills"), Seq(v1, v0), "skills", "", false)
  private def gav(v: MavenCentral.Version) = GroupArtifactVersion(sj.groupId, sj.artifactId, v)

  def spec = suite("McpSelectionSpec")(
    test("no skill parameters select every SkillsJar"):
      assertTrue(McpSelection.resolve(Chunk.empty, Seq(sj)) == Right(McpSelection.All))
    ,
    test("groupId:artifactId is its latest version, with a version that version"):
      assertTrue(
        McpSelection.resolve(Chunk("com.jamesward:skills"), Seq(sj)) == Right(McpSelection.Only(NonEmptyChunk(gav(v1)))),
        McpSelection.resolve(Chunk("com.jamesward:skills:0.0.19", "com.jamesward:skills:0.0.19"), Seq(sj)) == Right(McpSelection.Only(NonEmptyChunk(gav(v0)))),
      )
    ,
    test("anything else is refused"):
      val refused = List("com.jamesward", "com.jamesward:skills:", "com.jamesward:skills:0.0.1", "org.other:skills", "a:b:c:d", "com.jamesward:skills\n")
        .map(v => McpSelection.resolve(Chunk(v), Seq(sj)).isLeft)
      assertTrue(
        refused.forall(identity),
        McpSelection.resolve(Chunk.fill(McpSelection.maxSkills + 1)("com.jamesward:skills"), Seq(sj)) == Left(McpSelection.Error.TooMany),
      )
    ,
    test("the jar store deletes the least recently used jars not in use until the rest fit"):
      def stored(name: String, size: Long, at: Long) =
        gav(MavenCentral.Version(name)) -> JarStore.Slot.Stored(Path.of(name), size, Instant.ofEpochSecond(at))
      val state = JarStore.State(Map(stored("a", 40, 1), stored("b", 40, 2), stored("c", 40, 3), stored("d", 40, 4)), Map(gav(MavenCentral.Version("a")) -> 1))
      assertTrue(
        JarStore.evictions(state, 130).map(_._2.toString) == List("b"),
        JarStore.evictions(state, 100).map(_._2.toString) == List("b", "c"),
        JarStore.evictions(state, 200).isEmpty,
      )
  )

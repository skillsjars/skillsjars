import com.jamesward.zio_mavencentral.MavenCentral.GroupArtifactVersion
import zio.*

import java.nio.file.Path
import java.util.zip.ZipFile
import scala.jdk.CollectionConverters.*

/** The skills in a SkillsJar, under `META-INF/skills/`. */
object SkillsJarLayout:

  private val prefix = "META-INF/skills/"
  private val skillFile = "/SKILL.md"

  /** Each skill's directory relative to `META-INF/skills/` (e.g. `org/repo/skill`), from a jar's entry names. */
  def skillRoots(entryNames: Chunk[String]): Chunk[String] =
    entryNames.collect:
      case name if name.startsWith(prefix) && name.endsWith(skillFile) => name.stripPrefix(prefix).stripSuffix(skillFile)

  /** The skill directories in more than one jar, with those jars in the order given. */
  def conflicts(roots: Chunk[(GroupArtifactVersion, Chunk[String])]): Map[String, Chunk[GroupArtifactVersion]] =
    roots
      .flatMap((gav, skills) => skills.distinct.map(_ -> gav))
      .groupBy(_._1)
      .collect { case (root, owners) if owners.size > 1 => root -> owners.map(_._2) }

  def entryNames(jar: Path): Task[Chunk[String]] =
    ZIO.scoped:
      ZIO.fromAutoCloseable(ZIO.attemptBlockingIO(ZipFile(jar.toFile))).flatMap: zip =>
        ZIO.attemptBlockingIO(Chunk.fromIterable(zip.entries.nn.asScala.map(_.getName.nn).toSeq))

  /** A jar's file entries' sizes, as its central directory declares them (-1 where unknown). */
  def declaredSizes(jar: Path): Task[Chunk[Long]] =
    ZIO.scoped:
      ZIO.fromAutoCloseable(ZIO.attemptBlockingIO(ZipFile(jar.toFile))).flatMap: zip =>
        ZIO.attemptBlockingIO(Chunk.fromIterable(zip.entries.nn.asScala.filterNot(_.isDirectory).map(_.getSize).toSeq))

  /**
   * Whether a jar's entries, as its central directory declares them, are within what a deploy
   * allows (SkillFiles' limits), so loading its files into memory is bounded. Jars on Maven Central
   * can't be changed or deleted, so one that isn't is never loaded. (zio-http-mcp also stops reading
   * a skill past its own limit, whatever the jar declares.)
   */
  def withinLimits(sizes: Chunk[Long]): Boolean =
    sizes.size <= SkillFiles.maxFiles + 3 && sizes.forall(size => size >= 0 && size <= SkillFiles.maxFileBytes) &&
      sizes.sum <= SkillFiles.maxSkillBytes + 1024 * 1024

  def withinLimits(jar: Path): Task[Boolean] = declaredSizes(jar).map(withinLimits)

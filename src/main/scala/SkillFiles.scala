import Models.*
import zio.*

import java.io.File
import java.nio.file.{Files, LinkOption, Path}
import scala.jdk.CollectionConverters.*

/** A file of a skill: its path relative to the skill's directory, as segments. */
case class SkillFile(segments: List[String], path: Path, size: Long):
  def relative: String = segments.mkString("/")

/**
 * The files of a skill, from a directory of a repo an attacker controls. The security scan and the
 * jar both use this list, so what is published is what was scanned. Links are never followed, and a
 * name that would be unsafe as a jar entry, or a skill bigger than the limits, fails the skill.
 */
object SkillFiles:

  // within what the MCP server serves (zio-http-mcp's static-entry limits), so every published skill is served
  val maxFiles = 500
  val maxFileBytes: Long = 10L * 1024 * 1024
  val maxSkillBytes: Long = com.jamesward.ziohttp.mcp.McpSkillEntry.MaximumTotalBytes

  private def unsafeSegment(segment: String): Boolean =
    segment.isEmpty || segment == "." || segment == ".." || segment.exists(c => c == '\\' || c == ':' || c.isControl)

  // files and directories walked before giving up, so a tree of millions of entries is not listed
  private val maxEntries = maxFiles * 4

  def list(skillDir: File): IO[SkillError, List[SkillFile]] =
    val root = skillDir.toPath
    ZIO.attemptBlocking:
      // Files.walk doesn't follow links
      val paths = Files.walk(root)
      try paths.iterator.asScala.filterNot(_.equals(root)).take(maxEntries + 1).toList
      finally paths.close()
    .orDie
    .filterOrFail(_.size <= maxEntries)(SkillError.TooLarge(s"more than $maxFiles files"))
    .flatMap: paths =>
      ZIO.foreach(paths): path =>
        val segments = root.relativize(path).iterator.asScala.map(_.toString).toList
        val relative = segments.mkString("/")
        if relative.startsWith(".git") then ZIO.none
        else if segments.exists(unsafeSegment) then ZIO.fail(SkillError.UnsafeFile(relative, "the name can't be used in a jar"))
        else if Files.isSymbolicLink(path) then ZIO.fail(SkillError.UnsafeFile(relative, "symbolic links are not allowed"))
        else if Files.isDirectory(path, LinkOption.NOFOLLOW_LINKS) then ZIO.none
        else if !Files.isRegularFile(path, LinkOption.NOFOLLOW_LINKS) then ZIO.fail(SkillError.UnsafeFile(relative, "not a regular file"))
        else if segments.size > 1 && segments.last == "SKILL.md" then ZIO.fail(SkillError.UnsafeFile(relative, "a skill can't contain another SKILL.md"))
        else ZIO.attemptBlocking(Files.size(path)).orDie.map(size => Some(SkillFile(segments, path, size)))
    .map(_.flatten)
    .flatMap: files =>
      val total = files.map(_.size).sum
      files.find(_.size > maxFileBytes) match
        case Some(f) => ZIO.fail(SkillError.TooLarge(s"${f.relative} is larger than ${maxFileBytes / 1024 / 1024} MB"))
        case None if files.size > maxFiles => ZIO.fail(SkillError.TooLarge(s"more than $maxFiles files"))
        case None if total > maxSkillBytes => ZIO.fail(SkillError.TooLarge(s"larger than ${maxSkillBytes / 1024 / 1024} MB"))
        case None => ZIO.succeed(files)

import Models.*
import Versions.*
import com.jamesward.zio_mavencentral.MavenCentral
import zio.*
import zio.direct.*
import org.eclipse.jgit.api.{Git, ResetCommand}
import org.eclipse.jgit.lib.{ConfigConstants, ProgressMonitor}
import org.eclipse.jgit.revwalk.RevWalk
import org.virtuslab.yaml.*
import org.virtuslab.yaml.Node.*

import java.io.File
import java.net.URI
import java.net.http.{HttpClient, HttpRequest, HttpResponse}
import java.nio.file.{Files, LinkOption, Path}
import java.time.ZoneOffset
import scala.jdk.CollectionConverters.*

/**
 * Clones a public GitHub repo an anonymous client names and finds its skills. Everything in the repo
 * is the attacker's: links are checked out as plain files (`core.symlinks=false`), so nothing here or
 * later reads outside the clone, and the clone and the scan are bounded.
 */
object GitService:

  case class RepoInfo(
    skills: List[(SkillLocation, File)],
    version: MavenCentral.Version,
    licenses: List[License],
  )

  val cloneTimeout: Duration = 2.minutes
  val maxSkills = 300
  // directories walked looking for skills, so a tree of millions of directories is not listed
  private val maxDirectories = 20_000
  private val maxLicenseBytes = 1024 * 1024

  /** Why a checkout failed. */
  enum CheckoutFailure:
    case TimedOut
    case TagNotFound
    case Failed(cause: Throwable)

  def cloneAndScan(org: Org, repo: Repo, target: DeployTarget = DeployTarget.Head): ZIO[Scope, DeployError, RepoInfo] =
    defer:
      ZIO.fail(DeployError(org, repo, RepoErrorKind.InvalidName)).unless(Org.isValid(org.toString) && Repo.isValid(repo.toString)).run

      val tmpDir = ZIO.acquireRelease(
        ZIO.attemptBlocking(Files.createTempDirectory("skillsjars-")).orDie
      )(dir => ZIO.attemptBlocking(deleteTree(dir)).ignoreLogged).run

      val git = checkout(s"https://github.com/$org/$repo.git", tmpDir.toFile, target)
        .tapError:
          case CheckoutFailure.Failed(cause) => logCheckoutFailure(org, repo, cause)
          case CheckoutFailure.TimedOut | CheckoutFailure.TagNotFound => ZIO.unit
        .mapError:
          case CheckoutFailure.TimedOut => DeployError(org, repo, RepoErrorKind.TooLarge(s"cloning took longer than $cloneTimeout"))
          case CheckoutFailure.TagNotFound => DeployError(org, repo, RepoErrorKind.TagNotFound)
          case CheckoutFailure.Failed(_) => DeployError(org, repo, RepoErrorKind.NotFound)
        .run

      val version = target match
        case DeployTarget.Head => datedVersion(git).map(_.version).run
        // the version is what the checked out commit's own version is, not whatever the client sent
        case DeployTarget.Commit(requested) =>
          datedVersion(git).filterOrFail(_ == requested)(DeployError(org, repo, RepoErrorKind.InvalidVersion)).map(_.version).run
        case DeployTarget.Tag(tag) => tag.version

      val skillsDir = File(tmpDir.toFile, "skills")
      val scanRoot = if Files.isDirectory(skillsDir.toPath, LinkOption.NOFOLLOW_LINKS) then skillsDir else tmpDir.toFile
      val skillLocations = ZIO.attemptBlocking(findSkills(scanRoot, org, repo)).orDie
        .someOrFail(DeployError(org, repo, RepoErrorKind.TooLarge(s"more than $maxSkills skills or $maxDirectories directories")))
        .run

      ZIO.fail(DeployError(org, repo, RepoErrorKind.NoSkillsDirectory)).when(skillLocations.isEmpty).run
      validateNoOverlaps(org, repo, skillLocations).run

      val ghLicenses = fetchGitHubLicense(org, repo).run
      val licenses =
        if ghLicenses.nonEmpty then ghLicenses
        else ZIO.attemptBlocking(detectLicenses(tmpDir.toFile)).orDie.run
      RepoInfo(skillLocations, version, licenses)

  /**
   * The client is told "not found" whatever the failure. That's true, and nothing to log a problem for, when GitHub
   * says so (it asks for a login when a repo is private or missing). A cause can quote paths in the repo, so the
   * ERROR for this machine's own trouble has only what it is.
   */
  def logCheckoutFailure(org: Org, repo: Repo, failure: Throwable): UIO[Unit] =
    val messages = Iterator.iterate(failure)(_.getCause).takeWhile(_ != null).take(10).toList.flatMap(e => Option(e.getMessage))
    def says(texts: String*) = texts.find(text => messages.exists(_.contains(text)))
    if says("Authentication is required", "not authorized", "not found", "Invalid remote").isDefined then ZIO.logInfo(s"$org/$repo isn't a public GitHub repository")
    else
      ZIO.logWarningCause(s"cloning $org/$repo failed", Cause.fail(failure)) *>
        ZIO.foreachDiscard(says("No space left on device", "Too many open files", "Read-only file system"))(reason => ZIO.logError(s"cloning $org/$repo failed: $reason"))

  /** A ProgressMonitor that cancels the clone once `deadline` (java.lang.System.nanoTime) has passed. */
  private class Deadline(deadline: Long) extends ProgressMonitor:
    def start(totalTasks: Int): Unit = ()
    def beginTask(title: String, totalWork: Int): Unit = ()
    def update(completed: Int): Unit = ()
    def endTask(): Unit = ()
    def isCancelled: Boolean = java.lang.System.nanoTime > deadline
    def showDuration(enabled: Boolean): Unit = ()

  /**
   * Clone `uri` into `dir`, with links as plain files, at `target`: the default branch's head or a
   * tag (shallow clones of just that commit) or a commit (with the history). Fails with TimedOut after
   * cloneTimeout.
   */
  def checkout(uri: String, dir: File, target: DeployTarget): IO[CheckoutFailure, Git] =
    ZIO.attemptBlockingInterrupt:
      val resolved = target match
        // a clone of a tag the repo doesn't have fails like any other clone, so look first, for the
        // tag or else the other tag with its version (`v1.2.3` or `1.2.3`)
        case DeployTarget.Tag(tag) =>
          val refs = Git.lsRemoteRepository().setRemote(uri).setTags(true).setHeads(false).setTimeout(cloneTimeout.toSeconds.toInt)
            .call().asScala.map(_.getName).toSet
          tag.withSameVersion.find(t => refs.contains(t.ref)).map(DeployTarget.Tag(_))
        case DeployTarget.Head | DeployTarget.Commit(_) => Some(target)
      resolved.map: found =>
        val clone = Git.cloneRepository()
          .setURI(uri)
          .setDirectory(dir)
          .setNoCheckout(true)
          .setTimeout(cloneTimeout.toSeconds.toInt)
          .setProgressMonitor(Deadline(java.lang.System.nanoTime + cloneTimeout.toNanos))
        val ref = found match
          case DeployTarget.Head =>
            clone.setDepth(1)
            "HEAD"
          // a commit other than the head needs the history
          case DeployTarget.Commit(version) => version.commit
          case DeployTarget.Tag(tag) =>
            clone.setDepth(1).setBranch(tag.ref).setBranchesToClone(java.util.List.of(tag.ref))
            tag.ref
        val git = clone.call()
        val config = git.getRepository.getConfig
        config.setBoolean(ConfigConstants.CONFIG_CORE_SECTION, null, ConfigConstants.CONFIG_KEY_SYMLINKS, false)
        config.save()
        git.reset().setMode(ResetCommand.ResetType.HARD).setRef(ref).call()
        git
    .mapError(CheckoutFailure.Failed(_))
    .someOrFail(CheckoutFailure.TagNotFound)
    .timeoutFail(CheckoutFailure.TimedOut)(cloneTimeout)

  private def datedVersion(git: Git): UIO[DatedVersion] =
    ZIO.attemptBlocking:
      val repo = git.getRepository
      val head = repo.resolve("HEAD")
      val walk = RevWalk(repo)
      try DatedVersion(walk.parseCommit(head).getAuthorIdent.getWhenAsInstant.atZone(ZoneOffset.UTC).toLocalDate, head)
      finally walk.dispose()
    .orDie

  def validateNoOverlaps(org: Org, repo: Repo, skills: List[(SkillLocation, File)]): IO[DeployError, Unit] =
    val paths = skills.map(_._1.path)
    paths.combinations(2).collectFirst:
      case List(a, b) if a.startsWith(b) || b.startsWith(a) => (a, b)
    match
      case Some((a, b)) => ZIO.fail(DeployError(org, repo, RepoErrorKind.OverlappingSkills(a, b)))
      case None =>
        // `Foo/` and `foo/` (or `a.b/` and `ab/`) would be the same artifact, and fail the whole publish
        paths.groupBy(_.map(Models.sanitize)).values.find(_.size > 1) match
          case Some(a :: b :: _) => ZIO.fail(DeployError(org, repo, RepoErrorKind.SameArtifact(a, b)))
          case _ => ZIO.unit

  /** The directories with a SKILL.md under `repoDir`, or None past maxSkills or maxDirectories. */
  private def findSkills(repoDir: File, org: Org, repo: Repo): Option[List[(SkillLocation, File)]] =
    val paths = Files.walk(repoDir.toPath) // doesn't follow links
    try
      val dirs = paths.iterator.asScala
        .filter(p => Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS))
        .filterNot(p => repoDir.toPath.relativize(p).iterator.asScala.exists(_.toString.startsWith(".")))
        .take(maxDirectories + 1)
        .toList
      val skills = dirs
        .filter(d => Files.isRegularFile(d.resolve("SKILL.md"), LinkOption.NOFOLLOW_LINKS))
        .map(d => (SkillLocation(org, repo, repoDir.toPath.relativize(d).iterator.asScala.map(_.toString).toList.filter(_.nonEmpty)), d.toFile))
      Option.when(dirs.size <= maxDirectories && skills.size <= maxSkills)(skills)
    finally paths.close()

  private val licenseFileNames = List("LICENSE", "LICENSE.md", "LICENSE.txt", "LICENCE", "LICENCE.md", "LICENCE.txt")

  private def licenseFile(dir: File, name: String): Option[Path] =
    Some(dir.toPath.resolve(name)).filter(p => Files.isRegularFile(p, LinkOption.NOFOLLOW_LINKS) && Files.size(p) <= maxLicenseBytes)

  def detectLicenses(dir: File): List[License] =
    licenseFileNames.flatMap: name =>
      licenseFile(dir, name).flatMap: file =>
        detectLicenseType(String(Files.readAllBytes(file))).flatMap(Models.licenseFromSpdxId)
    .distinct

  def findLicenseFile(dir: File): Option[String] =
    licenseFileNames.find(name => licenseFile(dir, name).isDefined)

  private val gitHubTimeout = java.time.Duration.ofSeconds(10)

  // a token with no scopes (public data only): 5,000 requests an hour instead of 60
  private val gitHubToken: Option[String] = Option(java.lang.System.getenv("GITHUB_TOKEN")).filter(_.nonEmpty)

  def fetchGitHubLicense(org: Org, repo: Repo): UIO[List[License]] =
    ZIO.attemptBlocking:
      val client = HttpClient.newBuilder().connectTimeout(gitHubTimeout).build()
      val builder = HttpRequest.newBuilder()
        .uri(URI.create(s"https://api.github.com/repos/$org/$repo/license"))
        .header("Accept", "application/vnd.github.v3+json")
        .timeout(gitHubTimeout)
        .GET()
      // without a token GitHub allows 60 requests an hour per IP, after which licences come from files only
      gitHubToken.foreach(token => builder.header("Authorization", s"Bearer $token"))
      val response = client.send(builder.build(), HttpResponse.BodyHandlers.ofString())
      (response.statusCode(), response.body())
    .flatMap(gitHubLicenses(org, repo, _, _))
    .catchAll(e => ZIO.logWarningCause(s"GitHub's license of $org/$repo can't be read; using its files", Cause.fail(e)).as(Nil))

  /** The licenses in an answer of GitHub's license API. */
  def gitHubLicenses(org: Org, repo: Repo, status: Int, body: String): Task[List[License]] =
    status match
      case 200 =>
        ZIO.attempt:
          body.asNode.toOption.toList.flatMap:
            case MappingNode(m, _) =>
              m.collectFirst:
                case (ScalarNode("license", _), MappingNode(licenseMap, _)) =>
                  licenseMap.collectFirst:
                    case (ScalarNode("spdx_id", _), ScalarNode(id, _)) if id != "NOASSERTION" => id
              .flatten.flatMap(Models.licenseFromSpdxId).toList
            case _ => Nil
      case 404 => ZIO.succeed(Nil) // no license file GitHub recognizes
      case 401 => ZIO.logError("GitHub refuses GITHUB_TOKEN (401), so licenses come from files only").as(Nil)
      case _ => ZIO.logWarning(s"GitHub answered $status for the license of $org/$repo; using its files").as(Nil)

  private def detectLicenseType(content: String): Option[String] =
    val lower = content.toLowerCase
    if lower.contains("apache license") && lower.contains("version 2.0") then Some("Apache-2.0")
    else if lower.contains("mit license") || lower.contains("permission is hereby granted, free of charge") then Some("MIT")
    else if lower.contains("gnu general public license") && lower.contains("version 3") then Some("GPL-3.0")
    else if lower.contains("gnu general public license") && lower.contains("version 2") then Some("GPL-2.0")
    else if lower.contains("bsd 3-clause") || lower.contains("redistribution and use in source and binary forms") then Some("BSD-3-Clause")
    else if lower.contains("bsd 2-clause") then Some("BSD-2-Clause")
    else if lower.contains("mozilla public license") then Some("MPL-2.0")
    else if lower.contains("isc license") then Some("ISC")
    else None

  /** Delete `dir` and everything in it, deleting a link itself rather than what it points to. */
  def deleteTree(dir: Path): Unit =
    val paths = Files.walk(dir) // doesn't follow links
    try paths.iterator.asScala.toList.reverse.foreach(Files.deleteIfExists)
    finally paths.close()

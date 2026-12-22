import Models.*
import com.jamesward.zio_mavencentral.MavenCentral
import com.jamesward.zio_mavencentral.MavenCentral.MavenCentralRepo
import zio.*
import zio.concurrent.ConcurrentMap
import zio.direct.*
import zio.http.Client


class DeployJobs(
  jobs: ConcurrentMap[(Org, Repo, MavenCentral.Version), DeployJobStatus],
  // deploys (clone, scan and publish) running at once; anyone can start one, so more are refused
  permits: Semaphore,
):

  def start[A: Tag](org: Org, repo: Repo, maybeVersion: Option[MavenCentral.Version] = None): ZIO[Deployer[A] & A & Client & MavenCentralRepo & HerokuInference, DeployError, MavenCentral.Version] =
    defer:
      val versionPromise = Promise.make[DeployError, MavenCentral.Version].run
      permits.tryWithPermit(cloneAndDeploy[A](org, repo, maybeVersion, versionPromise))
        .someOrElseZIO(versionPromise.fail(DeployError(org, repo, RepoErrorKind.Busy)).unit)
        .disconnect.forkDaemon.run
      versionPromise.await.run

  def get(org: Org, repo: Repo, version: MavenCentral.Version): UIO[Option[DeployJobStatus]] =
    jobs.get((org, repo, version))

  private def cloneAndDeploy[A: Tag](org: Org, repo: Repo, maybeVersion: Option[MavenCentral.Version], versionPromise: Promise[DeployError, MavenCentral.Version]): ZIO[Deployer[A] & A & Client & MavenCentralRepo & HerokuInference, Nothing, Unit] =
    ZIO.scoped:
      defer:
        val repoInfo = GitService.cloneAndScan(org, repo, maybeVersion).tapError(e => versionPromise.fail(e)).run
        val version = maybeVersion.getOrElse(repoInfo.version)
        val key = (org, repo, version)

        versionPromise.succeed(version).run
        jobs.get(key).run match
          case Some(_) => ()
          case None =>
            jobs.putIfAbsent(key, DeployJobStatus.Running).run match
              case Some(_) => ()
              case None    => runDeploy[A](key, org, repo, version, repoInfo).run
    .catchAll: error =>
      versionPromise.fail(error).unit

  private def passed(findings: Map[String, List[SecurityFinding]]): Boolean =
    !findings.values.flatten.exists(f => f.severity == Severity.Critical || f.severity == Severity.High)

  private def scanSkill(location: SkillLocation, files: List[SkillFile]): ZIO[HerokuInference & Client & Scope, Nothing, Option[(SkillName, SkillError)]] =
    SecurityScanner.scan(files).fold(
      error => Some((location.skillName, error)),
      findings =>
        if passed(findings) then None
        else Some((location.skillName, SkillError.SecurityBlocked(findings)))
    )

  private def runDeploy[A: Tag](key: (Org, Repo, MavenCentral.Version), org: Org, repo: Repo, version: MavenCentral.Version, repoInfo: GitService.RepoInfo): ZIO[Deployer[A] & A & Scope & Client & MavenCentralRepo & HerokuInference, Nothing, Unit] =
    defer:
      val deployer = ZIO.service[Deployer[A]].run

      // Phase 1: Cheap validations (SKILL.md parsing, duplicate check, license)
      val validationResults = ZIO.foreach(repoInfo.skills): (location, skillDir) =>
        deployer.validateSkill(org, repo, version, location, skillDir, repoInfo.licenses)
          .fold(
            error => Left((location.skillName, error)),
            validated => Right(validated),
          )
      .run

      val validated = validationResults.collect { case Right(v) => v }
      val validationSkipped = validationResults.collect { case Left((n, e)) => n -> e }.toMap

      // Phase 2: Security scan only validated skills
      val scanResults = ZIO.foreach(validated): skill =>
        scanSkill(skill.location, skill.files)
      .run

      val securityBlocked = scanResults.flatten.toMap
      val passedSkills = validated.filterNot(v => securityBlocked.contains(v.location.skillName))
      val allSkipped = validationSkipped ++ securityBlocked

      if passedSkills.isEmpty then
        // Phase 3: Early exit if nothing valid
        jobs.put(key, DeployJobStatus.Failed(DeployJobError.NoPublishableSkills(allSkipped))).unit.run
      else
        // Phase 4: Build and deploy
        val done: ZIO[Deployer[A] & A & Scope & Client, DeployJobError, Unit] =
          defer:
            val deployResults = deployer.deployValidated(org, repo, version, passedSkills).run
            val allResults = allSkipped.map((name, error) => name -> SkillResult.Skipped(error)) ++ deployResults
            jobs.put(key, DeployJobStatus.Done(allResults)).unit.run
        done.run
    .timeoutFail(DeployJobError.PublishFailed(s"The deploy took longer than ${DeployJobs.deployTimeout}"))(DeployJobs.deployTimeout)
    .catchAll: (error: DeployJobError) =>
      jobs.put(key, DeployJobStatus.Failed(error)).unit
    // a defect still ends the job, so its version can be deployed again
    .catchAllDefect: defect =>
      ZIO.logErrorCause(s"deploy of $org/$repo $version died", Cause.die(defect)) *>
        jobs.put(key, DeployJobStatus.Failed(DeployJobError.PublishFailed("The deploy failed unexpectedly"))).unit


object DeployJobs:

  val concurrentDeploys = 2
  val deployTimeout: Duration = 15.minutes

  val live: ZLayer[Any, Nothing, DeployJobs] =
    ZLayer.fromZIO:
      ConcurrentMap.empty[(Org, Repo, MavenCentral.Version), DeployJobStatus]
        .zipWith(Semaphore.make(concurrentDeploys))(DeployJobs(_, _))

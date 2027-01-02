import Models.*
import Versions.*
import com.jamesward.zio_mavencentral.MavenCentral
import com.jamesward.zio_mavencentral.MavenCentral.MavenCentralRepo
import zio.*
import zio.concurrent.ConcurrentMap
import zio.direct.*
import zio.http.Client


class DeployJobs(
  jobs: ConcurrentMap[DeployJobs.Key, DeployJobStatus],
  // when each job finished; DeployJobs.sweep drops finished jobs after DeployJobs.keepFinished
  finishedAt: ConcurrentMap[DeployJobs.Key, java.time.Instant],
  // deploys (clone, scan and publish) running at once; anyone can start one, so more are refused
  permits: Semaphore,
):

  /** Record a job's final status. */
  def finish(key: DeployJobs.Key, status: DeployJobStatus): UIO[Unit] =
    jobs.put(key, status) *> Clock.instant.flatMap(finishedAt.put(key, _)).unit

  /** Drop the jobs that finished more than `keep` ago, so memory doesn't grow with every deploy. */
  def sweep(keep: Duration): UIO[Unit] =
    Clock.instant.flatMap: now =>
      finishedAt.toChunk.flatMap: finished =>
        ZIO.foreachDiscard(finished.filter((_, at) => at.plus(keep).isBefore(now))): (key, _) =>
          jobs.remove(key) *> finishedAt.remove(key)

  def start[A: Tag](org: Org, repo: Repo, target: DeployTarget = DeployTarget.Head): ZIO[Deployer[A] & A & Client & MavenCentralRepo & HerokuInference, DeployError, MavenCentral.Version] =
    inBackground(org, repo)(cloneAndDeploy[A](org, repo, target, _))

  /** Runs `deploy` past the request that starts it, and waits only until it completes its promise with the version. */
  def inBackground[R](org: Org, repo: Repo)(deploy: Promise[DeployError, MavenCentral.Version] => URIO[R, Unit]): ZIO[R, DeployError, MavenCentral.Version] =
    defer:
      val versionPromise = Promise.make[DeployError, MavenCentral.Version].run
      // a defect before there is a version must end the wait for it too
      val safeDeploy = deploy(versionPromise).catchAllDefect: defect =>
        ZIO.logErrorCause(s"deploy of $org/$repo died", Cause.die(defect)) *>
          versionPromise.fail(DeployError(org, repo, RepoErrorKind.Unexpected)).unit
      permits.tryWithPermit(safeDeploy)
        .someOrElseZIO(versionPromise.fail(DeployError(org, repo, RepoErrorKind.Busy)).unit)
        .disconnect.forkDaemon.run
      versionPromise.await.run

  def get(org: Org, repo: Repo, version: MavenCentral.Version): UIO[Option[DeployJobStatus]] =
    jobs.get((org, repo, version))

  private def cloneAndDeploy[A: Tag](org: Org, repo: Repo, target: DeployTarget, versionPromise: Promise[DeployError, MavenCentral.Version]): ZIO[Deployer[A] & A & Client & MavenCentralRepo & HerokuInference, Nothing, Unit] =
    ZIO.scoped:
      defer:
        val repoInfo = GitService.cloneAndScan(org, repo, target).tapError(e => versionPromise.fail(e)).run
        val version = repoInfo.version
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

  private def runDeploy[A: Tag](key: DeployJobs.Key, org: Org, repo: Repo, version: MavenCentral.Version, repoInfo: GitService.RepoInfo): ZIO[Deployer[A] & A & Scope & Client & MavenCentralRepo & HerokuInference, Nothing, Unit] =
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
        finish(key, DeployJobStatus.Failed(DeployJobError.NoPublishableSkills(allSkipped))).run
      else
        // Phase 4: Build and deploy
        val done: ZIO[Deployer[A] & A & Scope & Client, DeployJobError, Unit] =
          defer:
            val deployResults = deployer.deployValidated(org, repo, version, passedSkills).run
            val allResults = allSkipped.map((name, error) => name -> SkillResult.Skipped(error)) ++ deployResults
            finish(key, DeployJobStatus.Done(allResults)).run
        done.run
    .timeoutFail(DeployJobs.timedOut)(DeployJobs.deployTimeout)
    .catchAll: (error: DeployJobError) =>
      ZIO.logWarning(s"deploy of $org/$repo $version took longer than ${DeployJobs.deployTimeout}").when(error eq DeployJobs.timedOut) *>
        finish(key, DeployJobStatus.Failed(error))
    // a defect still ends the job, so its version can be deployed again
    .catchAllDefect: defect =>
      ZIO.logErrorCause(s"deploy of $org/$repo $version died", Cause.die(defect)) *>
        finish(key, DeployJobStatus.Failed(DeployJobError.PublishFailed("The deploy failed unexpectedly")))


object DeployJobs:

  val concurrentDeploys = 2
  val deployTimeout: Duration = 15.minutes
  private val timedOut: DeployJobError = DeployJobError.PublishFailed(s"The deploy took longer than $deployTimeout")

  type Key = (Org, Repo, MavenCentral.Version)

  // how long a finished deploy's page stays available
  val keepFinished: Duration = 1.day

  def make(permits: Long = concurrentDeploys): UIO[DeployJobs] =
    defer:
      DeployJobs(ConcurrentMap.empty[Key, DeployJobStatus].run, ConcurrentMap.empty[Key, java.time.Instant].run, Semaphore.make(permits).run)

  val live: ZLayer[Any, Nothing, DeployJobs] =
    ZLayer.scoped:
      make().tap(jobs => jobs.sweep(keepFinished).repeat(Schedule.spaced(10.minutes)).forkScoped)

import com.jamesward.zio_mavencentral.MavenCentral
import com.jamesward.zio_mavencentral.MavenCentral.GroupArtifactVersion
import zio.*

import java.nio.file.{Files, Path}
import scala.jdk.CollectionConverters.*

/**
 * SkillsJars' jar files on local disk, fetched once each (a version on Maven Central never changes).
 * Past `maxBytes` the least recently used jars that aren't in use are deleted. The directory is the
 * process's own (a dyno's filesystem goes when it restarts, daily).
 */
final case class JarStore(dir: Path, fetcher: JarFetcher, state: Ref[JarStore.State], maxBytes: Long):
  import JarStore.*

  /**
   * `use` with the jars of `gavs` that could be fetched (a failure is logged and the jar left out),
   * which aren't deleted while it runs. Fetching isn't interrupted (it's the acquire), so a jar a
   * cancelled request started is still stored.
   */
  def withJars[R, E, A](gavs: Chunk[GroupArtifactVersion])(use: Chunk[(GroupArtifactVersion, Path)] => ZIO[R, E, A]): ZIO[R, E, A] =
    ZIO.acquireReleaseWith(
      ZIO.foreachPar(gavs)(gav => acquire(gav).map(path => Some(gav -> path)).catchAllCause(cause =>
        ZIO.logWarningCause(s"MCP skills: fetching $gav failed; skipped", cause).as(None)
      )).withParallelism(parallelism).map(_.flatten)
    )(held => ZIO.foreachDiscard(held)((gav, _) => release(gav)))(use)

  private def acquire(gav: GroupArtifactVersion): Task[Path] =
    for
      now     <- Clock.instant
      fetched <- Promise.make[Throwable, Path]
      next    <- state.modify: s =>
                   val used = s.copy(users = s.users.updated(gav, s.users.getOrElse(gav, 0) + 1))
                   s.slots.get(gav) match
                     case Some(stored: Slot.Stored) => (ZIO.succeed(stored.path), used.copy(slots = used.slots.updated(gav, stored.copy(lastUsed = now))))
                     case Some(Slot.Fetching(done)) => (done.await, used)
                     case None => (fetch(gav, fetched), used.copy(slots = used.slots.updated(gav, Slot.Fetching(fetched))))
      path    <- next.onError(_ => release(gav))
    yield path

  private def fetch(gav: GroupArtifactVersion, done: Promise[Throwable, Path]): Task[Path] =
    val path = dir.resolve(s"${gav.groupId}-${gav.artifactId}-${gav.version}.jar").nn
    val download =
      for
        _    <- fetcher.fetch(gav, path).mapError:
                  case e: Throwable => e
                  case notFound => RuntimeException(s"$gav is not on Maven Central: $notFound")
        size <- ZIO.attemptBlockingIO(Files.size(path))
        now  <- Clock.instant
        _    <- state.update(s => s.copy(slots = s.slots.updated(gav, Slot.Stored(path, size, now))))
      yield path
    download.onExit:
      case Exit.Success(p) => done.succeed(p)
      // waiters see the failure, and the next acquire fetches it again (the file goes first, while
      // the slot still makes any other acquire wait)
      case Exit.Failure(cause) =>
        ZIO.attemptBlockingIO(Files.deleteIfExists(path)).ignoreLogged *>
          state.update(s => s.copy(slots = s.slots.removed(gav))) *>
          done.fail(cause.squash)

  private def release(gav: GroupArtifactVersion): UIO[Unit] =
    state.modify: s =>
      val users = s.users.getOrElse(gav, 0) - 1
      val released = s.copy(users = if users > 0 then s.users.updated(gav, users) else s.users.removed(gav))
      val evicted = evictions(released, maxBytes)
      (evicted, released.copy(slots = released.slots -- evicted.map(_._1)))
    .flatMap: evicted =>
      ZIO.foreachDiscard(evicted)((_, path) => ZIO.attemptBlockingIO(Files.deleteIfExists(path)).ignoreLogged)

object JarStore:

  enum Slot:
    case Fetching(done: Promise[Throwable, Path])
    case Stored(path: Path, size: Long, lastUsed: java.time.Instant)

  /** Each jar's slot, and how many `withJars` are using it. */
  final case class State(slots: Map[GroupArtifactVersion, Slot], users: Map[GroupArtifactVersion, Int])

  private val parallelism = 16
  // a deploy's jar is at most ~17 MB (SkillsJarLayout.withinLimits) and the catalog's latest jars are far less
  val maxBytes: Long = 512L * 1024 * 1024

  /** The stored jars not in use to delete, least recently used first, until the rest fit in `maxBytes`. */
  def evictions(state: State, maxBytes: Long): List[(GroupArtifactVersion, Path)] =
    val stored = state.slots.toList.collect { case (gav, s: Slot.Stored) => (gav, s) }
    val excess = stored.map(_._2.size).sum - maxBytes
    val candidates = stored.filterNot((gav, _) => state.users.contains(gav)).sortBy(_._2.lastUsed)
    // the bytes freed before each candidate: delete while that's short of the excess
    candidates.zip(candidates.scanLeft(0L)(_ + _._2.size))
      .takeWhile((_, freedBefore) => freedBefore < excess)
      .map { case ((gav, s), _) => gav -> s.path }

  def make(fetcher: JarFetcher, maxBytes: Long = maxBytes): ZIO[Scope, Throwable, JarStore] =
    for
      dir   <- ZIO.acquireRelease(ZIO.attemptBlockingIO(Files.createTempDirectory("skillsjars-jars").nn)): dir =>
                 ZIO.attemptBlockingIO:
                   val paths = Files.walk(dir).nn
                   try paths.iterator.nn.asScala.toList.reverse.foreach(Files.deleteIfExists(_))
                   finally paths.close()
                 .ignoreLogged
      state <- Ref.make(State(Map.empty, Map.empty))
    yield JarStore(dir, fetcher, state, maxBytes)

  val layer: RLayer[JarFetcher, JarStore] =
    ZLayer.scoped(ZIO.serviceWithZIO[JarFetcher](make(_)))

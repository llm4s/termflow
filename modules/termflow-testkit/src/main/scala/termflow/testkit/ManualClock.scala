package termflow.testkit

import termflow.tui.Clock

import java.time.Instant
import java.time.ZoneId
import java.time.ZoneOffset
import scala.collection.mutable
import scala.concurrent.duration.FiniteDuration

/**
 * Deterministic [[Clock]] for snapshot tests: virtual time only moves forward
 * when [[advance]] is called, and scheduled tasks fire synchronously on the
 * advancing thread. No real timers, no sleeps.
 *
 * `Sub.Every` subscriptions registered against a `TestRuntimeCtx` (whose
 * [[termflow.tui.RuntimeCtx.clock]] is a `ManualClock`) schedule their ticks
 * here. [[TuiTestDriver.advanceTime]] then advances this clock one tick at a
 * time and applies each tick to the app before the next one fires.
 *
 * Tick semantics: a task scheduled with period `p` first fires `p`
 * milliseconds after it was scheduled, then every `p` thereafter — so
 * `advance(N * p)` produces exactly `N` ticks. Unlike the real
 * [[termflow.tui.SystemClock]], there is no immediate fire at scheduling
 * time; this gives tests an exact advance→tick correspondence.
 *
 * @param startMillis Initial epoch-millis value reported by [[instant]].
 * @param zone        Zone used when deriving local date/time from [[instant]];
 *                    defaults to UTC so goldens are machine-independent.
 */
final class ManualClock(startMillis: Long = 0L, override val zone: ZoneId = ZoneOffset.UTC) extends Clock:

  final private class Task(val periodMillis: Long, val run: () => Unit):
    var nextFireAt: Long = 0L

  private val lock      = new Object
  private var nowMillis = startMillis
  private val tasks     = mutable.ArrayBuffer.empty[Task]

  /** Current virtual time in epoch milliseconds. */
  def currentMillis: Long = lock.synchronized(nowMillis)

  override def instant(): Instant = Instant.ofEpochMilli(currentMillis)

  override def schedulePeriodic(periodMillis: Long, task: () => Unit): Clock.Cancelable =
    require(periodMillis > 0, s"periodMillis must be > 0, was $periodMillis")
    val t = new Task(periodMillis, task)
    lock.synchronized {
      t.nextFireAt = nowMillis + periodMillis
      val _ = tasks.append(t)
    }
    new Clock.Cancelable:
      override def cancel(): Unit =
        lock.synchronized {
          val _ = tasks.subtractOne(t)
        }

  /** Advance virtual time by `duration`. See [[advance(deltaMillis:Long)*]]. */
  def advance(duration: FiniteDuration): Unit = advance(duration.toMillis)

  /**
   * Advance virtual time by `deltaMillis`, firing every scheduled task once
   * for each whole period that elapses, in chronological order across all
   * tasks. Tasks due at the same time fire in the order they were scheduled.
   * Each task's thunk runs while [[instant]] reports that task's own fire
   * time; after the advance completes the clock reads `start + delta`.
   *
   * A task may cancel or schedule tasks, which affects the rest of the
   * advance. This only runs the tasks: `Sub.Every` ticks are published but no
   * `update` runs. Use [[TuiTestDriver.advanceTime]] to drive an app.
   */
  def advance(deltaMillis: Long): Unit =
    require(deltaMillis >= 0, s"deltaMillis must be >= 0, was $deltaMillis")
    val target = currentMillis + deltaMillis
    while fireNext(target) do ()

  /**
   * Move to the next firing due at or before `targetMillis`, run it and return
   * `true`. With nothing due, move to `targetMillis` and return `false`.
   */
  private[testkit] def fireNext(targetMillis: Long): Boolean =
    val due = lock.synchronized {
      val next = tasks.iterator.filter(_.nextFireAt <= targetMillis).minByOption(_.nextFireAt)
      next match
        case Some(t) =>
          nowMillis = t.nextFireAt
          t.nextFireAt += t.periodMillis
        case None => nowMillis = math.max(nowMillis, targetMillis)
      next
    }
    due.foreach(_.run())
    due.nonEmpty

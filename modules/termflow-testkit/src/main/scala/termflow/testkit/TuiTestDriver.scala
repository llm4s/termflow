package termflow.testkit

import termflow.tui.AnsiRenderer
import termflow.tui.AnsiRenderer.RenderFrame
import termflow.tui.Cmd
import termflow.tui.Role
import termflow.tui.Semantic
import termflow.tui.Sub
import termflow.tui.TermFlowError
import termflow.tui.TuiApp

import scala.collection.mutable
import scala.compiletime.uninitialized
import scala.concurrent.duration.FiniteDuration
import scala.util.Failure
import scala.util.Success

/**
 * Drives a `TuiApp` synchronously for tests, without spawning the real
 * `TuiRuntime` loop.
 *
 * The driver calls `app.init`, `app.update`, and `app.view` directly, then
 * renders each resulting `RootNode` through `AnsiRenderer.buildFrame` to
 * produce a cell-matrix `RenderFrame` that can be compared against golden
 * snapshots.
 *
 * Cmd semantics roughly mirror `TuiRuntime.processCommand`
 * (`TuiRuntime.scala:150-175`), but `FCmd` tasks must already be completed
 * (`Future.successful` or equivalent) — the driver does NOT block. A
 * non-completed future raises an `IllegalStateException` with guidance.
 *
 * `Sub.InputKey` and `Sub.TerminalResize` subscriptions are intentionally never
 * started, and `Sub.Every` timers only tick in virtual time, when a test calls
 * [[advanceTime]], so tests are fully deterministic. Tests that want to
 * simulate keyboard input should construct the wrapping `Msg` directly (e.g.
 * `SyncCounter.Msg.ConsoleInputKey`) and call `send`.
 */
final class TuiTestDriver[Model, Msg](
  app: TuiApp[Model, Msg],
  val ctx: TestRuntimeCtx[Msg]
):

  private var _model: Model                                        = uninitialized
  private var _initialized: Boolean                                = false
  private var _exited: Boolean                                     = false
  private val pending: mutable.Queue[Cmd[Msg]]                     = mutable.Queue.empty
  private val observed: mutable.ArrayBuffer[Cmd[Msg]]              = mutable.ArrayBuffer.empty
  private val errors: mutable.ArrayBuffer[TermFlowError]           = mutable.ArrayBuffer.empty
  private val attentionRequests: mutable.ArrayBuffer[Unit]         = mutable.ArrayBuffer.empty
  private val notifications: mutable.ArrayBuffer[(String, String)] = mutable.ArrayBuffer.empty

  /** Current model. Throws if `init` hasn't been called yet. */
  def model: Model =
    if !_initialized then throw new IllegalStateException("TuiTestDriver.model accessed before init()")
    _model

  /** `true` after a `Cmd.Exit` has been observed. */
  def exited: Boolean = _exited

  /** Every `Cmd` the driver processed since construction, in order. */
  def cmds: List[Cmd[Msg]] = observed.toList

  /** Every `TermFlowError` surfaced via `Cmd.TermFlowErrorCmd` since construction. */
  def observedErrors: List[TermFlowError] = errors.toList

  /** Number of `Cmd.RequestAttention` commands the driver has processed. */
  def attentionCount: Int = attentionRequests.size

  /**
   * Title / body pairs from every `Cmd.Notify` the driver has processed,
   * in order. Useful for asserting that a flow surfaces the right
   * notification at the right moment.
   */
  def observedNotifications: List[(String, String)] = notifications.toList

  /** Render the current model to a frame. Throws if `init` hasn't been called. */
  def frame: RenderFrame =
    AnsiRenderer.buildFrame(app.view(model))

  /**
   * The elements of the current view, as a tree. While a modal overlay is
   * open, only the elements of the topmost one. See [[termflow.tui.Semantic.of]].
   */
  def semantics: List[Semantic] = Semantic.of(app.view(model))

  /**
   * The one element with this role and exact label. Fails with a list of the
   * available elements when there is none, or more than one.
   */
  def find(role: Role, label: String): Semantic =
    val available = flatten(semantics)
    available.filter(s => s.role == role && s.label == label) match
      case List(one) => one
      case matches =>
        val found = if matches.isEmpty then "No" else matches.size.toString
        val all =
          if available.isEmpty then " none" else available.map(s => s"\n  ${s.role} \"${s.label}\"").mkString
        throw new AssertionError(s"$found elements match $role \"$label\". Available:$all")

  /** Every element with this role, in drawing order. */
  def findAll(role: Role): List[Semantic] = flatten(semantics).filter(_.role == role)

  /** The innermost focused element: a focused button rather than the dialog around it. */
  def focused: Option[Semantic] =
    def innermost(elements: List[Semantic]): Option[Semantic] =
      elements.flatMap(s => innermost(s.children).orElse(Option.when(s.focused)(s))).headOption
    innermost(semantics)

  private def flatten(elements: List[Semantic]): List[Semantic] =
    elements.flatMap(s => s :: flatten(s.children))

  /**
   * Call `app.init(ctx)`, store the initial model, and apply the startup `Cmd`.
   *
   * Subscriptions the app registers via `Sub.*` factories pass through
   * [[TestRuntimeCtx.registerSub]], which deliberately does not invoke
   * `Sub.start()`. Combined with the deferred-start design shared by
   * `Sub.Every` (see `llm4s/termflow#92`) and `Sub.InputKey` (see
   * `llm4s/termflow#110`), this means every framework-provided sub stays
   * dormant in tests — no race-prone timer ticks or input threads land in
   * the model.
   */
  def init(): Unit =
    if _initialized then throw new IllegalStateException("TuiTestDriver.init() called twice")
    val initial = app.init(ctx)
    _model = initial.model
    _initialized = true
    enqueueCtxQueue()
    pending.enqueue(initial.cmd)
    processPending()

  /**
   * Dispatch a message through `app.update` and apply the resulting `Cmd`.
   *
   * Any commands the app or its (neutered) subscriptions published via
   * `ctx.publish` during `update` are drained and applied in order after the
   * direct result, mirroring the runtime loop's ordering.
   */
  def send(msg: Msg): Unit =
    if !_initialized then throw new IllegalStateException("TuiTestDriver.send() called before init()")
    if _exited then throw new IllegalStateException("TuiTestDriver.send() called after Cmd.Exit")
    dispatch(msg)
    processPending()

  /** Advance virtual time by `duration`. See [[advanceTime(durationMillis:Long)*]]. */
  def advanceTime(duration: FiniteDuration): Unit = advanceTime(duration.toMillis)

  /**
   * Advance the test [[ManualClock]] by `durationMillis`, one `Sub.Every` tick
   * at a time: each tick's message and the commands that follow from it are
   * applied through `app.update` before the next tick fires. So `update` reads
   * the tick's own time from `ctx.clock`, and a handler that cancels, replaces
   * or starts a timer affects the rest of the advance. Ticks fire in
   * chronological order; those due at the same time fire in the order their
   * timers were started.
   *
   * Commands already published to the context are applied first. Afterwards the
   * clock reads exactly `start + durationMillis`, unless the app exits: then
   * nothing more fires and the clock stays at the time of the exit.
   *
   * Timers run against the manual clock, so no threads spawn; input and resize
   * subs stay dormant. A timer with period `p` first ticks `p` ms after it was
   * registered, so `advanceTime(N * p)` yields `N` ticks.
   */
  def advanceTime(durationMillis: Long): Unit =
    if !_initialized then throw new IllegalStateException("TuiTestDriver.advanceTime() called before init()")
    if _exited then throw new IllegalStateException("TuiTestDriver.advanceTime() called after Cmd.Exit")
    require(durationMillis >= 0, s"durationMillis must be >= 0, was $durationMillis")
    val target = ctx.manualClock.currentMillis + durationMillis
    settle()
    while !_exited && ctx.manualClock.fireNext(target) do settle()

  /** Apply everything published so far, then start any timer registered meanwhile. */
  private def settle(): Unit =
    enqueueCtxQueue()
    processPending()
    ctx.registeredSubs.foreach {
      case t: Sub.TimerSub[?] => t.start()
      case _                  => ()
    }

  private def dispatch(msg: Msg): Unit =
    val next = app.update(_model, msg, ctx)
    _model = next.model
    enqueueCtxQueue()
    pending.enqueue(next.cmd)

  private def enqueueCtxQueue(): Unit =
    ctx.drainCmds().foreach(pending.enqueue(_))

  private def processPending(): Unit =
    while pending.nonEmpty && !_exited do applyCmd(pending.dequeue())

  private def applyCmd(cmd: Cmd[Msg]): Unit =
    observed += cmd
    cmd match
      case Cmd.NoCmd     => ()
      case Cmd.Exit      => _exited = true
      case Cmd.GCmd(msg) => dispatch(msg)
      case Cmd.TermFlowErrorCmd(e) =>
        errors += e
      case Cmd.RequestAttention =>
        attentionRequests += (())
      case Cmd.Notify(title, body) =>
        notifications += ((title, body))
      case fc: Cmd.FCmd[a, ?] =>
        // Mirror runtime: onEnqueue fires immediately (synchronously), then
        // resolve the future eagerly. Tests must supply Future.successful.
        fc.onEnqueue match
          case Some(m) => pending.enqueue(Cmd.GCmd(m).asInstanceOf[Cmd[Msg]])
          case None    => pending.enqueue(Cmd.NoCmd)
        fc.task.value match
          case Some(Success(v)) =>
            pending.enqueue(fc.toCmd(v).asInstanceOf[Cmd[Msg]])
          case Some(Failure(e)) =>
            errors += TermFlowError.Unexpected(
              Option(e.getMessage).getOrElse(e.getClass.getSimpleName),
              Some(e)
            )
          case None =>
            throw new IllegalStateException(
              "TuiTestDriver received Cmd.FCmd with a non-completed Future. " +
                "Snapshot tests must use Future.successful or pre-resolved futures."
            )

object TuiTestDriver:

  /** Build a driver with a fresh `TestRuntimeCtx` of the given terminal dimensions. */
  def apply[Model, Msg](app: TuiApp[Model, Msg], width: Int, height: Int): TuiTestDriver[Model, Msg] =
    new TuiTestDriver[Model, Msg](app, TestRuntimeCtx[Msg](width, height))

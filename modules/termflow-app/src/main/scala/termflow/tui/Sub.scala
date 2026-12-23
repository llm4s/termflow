package termflow.tui

import termflow.tui.KeyDecoder.InputKey

import java.io.Reader
import java.util.concurrent.Executors
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicBoolean
import scala.util.Failure
import scala.util.Try
import scala.util.control.NonFatal

/**
 * A subscription represents a long-running background task that emits messages.
 *
 * Subscriptions are used for:
 *  - Keyboard input (`Sub.InputKey`)
 *  - Timers (`Sub.Every`)
 *  - Terminal resize detection (`Sub.TerminalResize`)
 *
 * Subscriptions should be cancelled when no longer needed to free resources.
 * Register subscriptions with `RuntimeCtx.registerSub` for automatic cleanup on exit.
 *
 * @tparam Msg The message type emitted by this subscription
 */
trait Sub[+Msg]:

  /** Returns true if the subscription is still active. */
  def isActive: Boolean

  /** Cancel the subscription and release associated resources. */
  def cancel(): Unit

  /**
   * Begin any background activity (timers, reader threads, …).
   *
   * The default is a no-op for back-compat with `Sub` implementations that
   * start their work eagerly in their constructor. Deferred-start factories
   * — [[Sub.Every]] (timer scheduler) and [[Sub.InputKeyFromSource]]
   * (keyboard reader thread) — override this so the registering context
   * decides when the work actually begins:
   *
   *   - `LocalCmdBus.registerSub` calls `start()` immediately after recording
   *     the sub, preserving existing production behaviour.
   *   - `TestRuntimeCtx.registerSub` deliberately does **not** call `start()`,
   *     so both timer- and input-driven subs stay dormant inside the testkit.
   *   - Wrapper decorators (e.g. a future `Devtools.wrap`) can intercept the
   *     inner app's `registerSub`, swap its input source for their own, and
   *     skip calling `start()` on the original — all without racing for
   *     keystrokes.
   *
   * Calling `start()` more than once must be safe — the contract is "start if
   * not already started".
   */
  def start(): Unit = ()

object Sub:

  /**
   * Marker for subscriptions whose primary job is delivering keyboard
   * input to the app.
   *
   * Decorators that want to intercept the user's keystrokes (the most
   * prominent example is [[Devtools.wrap]]) use this marker to tell
   * input-sources apart from timer-/resize-style subs: the decorator
   * swallows [[InputSub]]s so it can feed the inner app its own input
   * stream, while still starting all other subs normally.
   *
   * Only [[InputKeyFromSource]] extends this today — apps rarely need
   * to construct an `InputSub` by hand, but custom key sources may
   * extend it to opt into the same treatment.
   */
  trait InputSub[+Msg] extends Sub[Msg]

  /**
   * Marker for timer subscriptions whose ticks are driven by a [[Clock]]
   * ([[Every]] is the only one today).
   *
   * The testkit uses this marker to tell timers apart from input-/resize-style
   * subs so it can start exactly the clock-driven ones against a `ManualClock`
   * during `advanceTime` (including those registered by a tick's `update`),
   * while leaving thread-spawning subs dormant.
   */
  trait TimerSub[+Msg] extends Sub[Msg]

  private def autoRegisterIfRuntimeCtx[Msg](sub: Sub[Msg], sink: EventSink[Msg]): Sub[Msg] =
    sink match
      case ctx: RuntimeCtx[?] =>
        ctx.asInstanceOf[RuntimeCtx[Msg]].registerSub(sub)
      case _ =>
        // Non-RuntimeCtx sinks don't get the registerSub hook, so honour the
        // start contract here to preserve eager-start semantics for existing
        // call sites that pass a bare EventSink.
        sub.start()
        sub

  /** The command for `msg`, or for the error if it throws, so that the thread that calls it carries on. */
  private[tui] def messageOrError[Msg](msg: => Msg): Cmd[Msg] =
    try Cmd.GCmd(msg)
    catch case NonFatal(e) => Cmd.TermFlowErrorCmd(TermFlowError.Unexpected(TuiRuntime.unexpectedMessage(e), Some(e)))

  /** A no-op subscription. Useful as a placeholder in model fields. */
  case object NoSub extends Sub[Nothing]:
    override def isActive: Boolean = false
    override def cancel(): Unit    = ()

  /**
   * Create a timer subscription that fires at a fixed interval.
   *
   * Each tick publishes `Cmd.GCmd(msg())` through `sink`. The thunk runs on
   * the scheduler owned by the sink's [[Clock]], so `msg()` must not block.
   *
   * A tick is skipped, without calling `msg`, while the previous tick of this
   * timer still waits for the runtime. So a slow `update` gets fewer ticks:
   * to measure time, read [[RuntimeCtx.clock]] instead of counting ticks.
   *
   * If `msg` throws, the error is shown and the timer goes on. The stack trace
   * is logged only for the first of several failing ticks in a row.
   *
   * Ticks are scheduled through the clock resolved from `sink`: a
   * [[RuntimeCtx]] supplies its [[RuntimeCtx.clock]] (the real [[SystemClock]]
   * in production, a `ManualClock` under the testkit), while a bare
   * `EventSink` falls back to [[SystemClock]]. The schedule is created lazily
   * by [[Sub.start]] rather than in this factory, so `TestRuntimeCtx` can keep
   * timers dormant during snapshot tests (it does not call `start()` on
   * registered subs). For all production paths (`LocalCmdBus.registerSub`,
   * bare `EventSink` sinks) `start()` runs synchronously immediately after
   * construction, preserving the original eager-start behaviour.
   *
   * @param millis Interval between ticks, in milliseconds.
   * @param msg Thunk producing the next message on each tick.
   * @param sink Where to publish ticks. When called with a [[RuntimeCtx]]
   *             the subscription auto-registers for cleanup on exit.
   */
  def Every[Msg](millis: Long, msg: () => Msg, sink: EventSink[Msg]): Sub[Msg] =
    val clock = sink match
      case ctx: RuntimeCtx[?] => ctx.clock
      case _                  => SystemClock
    val sub = new TimerSub[Msg]:
      private val lock                               = new Object
      @volatile private var active                   = true
      @volatile private var handle: Clock.Cancelable = null
      private val tickWaiting                        = new AtomicBoolean(false)
      // Only used on the scheduler thread.
      private var lastFailed = false

      private def tick(): Unit =
        if tickWaiting.compareAndSet(false, true) then
          val cmd = messageOrError(msg()) match
            // The runtime logs the cause: once is enough for a timer that keeps failing.
            case Cmd.TermFlowErrorCmd(TermFlowError.Unexpected(text, _)) if lastFailed =>
              Cmd.TermFlowErrorCmd(TermFlowError.Unexpected(text))
            case other => other
          lastFailed = cmd match
            case Cmd.TermFlowErrorCmd(_) => true
            case _                       => false
          sink.publishTick(cmd, () => tickWaiting.set(false))

      override def start(): Unit =
        lock.synchronized {
          if handle == null && active then handle = clock.schedulePeriodic(millis, () => tick())
        }

      override def isActive: Boolean = active

      override def cancel(): Unit =
        lock.synchronized {
          active = false
          if handle != null then handle.cancel()
        }
    autoRegisterIfRuntimeCtx(sub, sink)

  /**
   * Create a keyboard-input subscription from an explicit
   * [[TerminalKeySource]].
   *
   * Each decoded [[KeyDecoder.InputKey]] is wrapped with `msg` and published
   * to `sink`. Read failures are surfaced via `onError`.
   *
   * The producer thread is constructed lazily by [[Sub.start]] rather than
   * in this factory so `TestRuntimeCtx` can keep input subs dormant during
   * snapshot tests, and wrapper decorators can intercept the inner app's
   * input subscription by swapping it for their own before `start()`
   * is called. Production callers (`LocalCmdBus.registerSub` and bare
   * `EventSink` sinks routed through [[autoRegisterIfRuntimeCtx]]) get
   * `start()` invoked synchronously right after construction, so the
   * observable behaviour is identical to the eager version.
   *
   * Most apps should prefer [[InputKey]], which uses the runtime context's
   * terminal reader.
   */
  private def inputKeyFromSourceFactory[Msg](
    sourceFactory: () => TerminalKeySource,
    closeUnstarted: () => Unit,
    msg: InputKey => Msg,
    onError: Throwable => Msg,
    sink: EventSink[Msg]
  ): Sub[Msg] =
    val sub = new InputSub[Msg]:
      private val lock                                = new Object
      @volatile private var active                    = true
      @volatile private var source: TerminalKeySource = null
      @volatile private var thread: Thread            = null

      override def start(): Unit =
        lock.synchronized {
          if thread == null && active then
            val startedSource = sourceFactory()
            source = startedSource
            thread = ThreadUtils.startThread(() =>
              try
                while active do
                  startedSource.next() match
                    case InputRead.Key(key) =>
                      if active then sink.publish(messageOrError(msg(key)))
                    case InputRead.End =>
                      active = false
                    case InputRead.Failed(_: InterruptedException) =>
                      active = false
                    case InputRead.Failed(err) =>
                      if active then sink.publish(messageOrError(onError(err)))
              catch
                case _: InterruptedException =>
                  ()
                case e: Throwable =>
                  if active then sink.publish(Cmd.GCmd(onError(e)))
            )
        }

      override def isActive: Boolean = active

      override def cancel(): Unit =
        lock.synchronized {
          active = false
          if source == null then closeUnstarted()
          else
            source.close() match
              case Failure(_) => ()
              case _          => ()
          if thread != null then
            thread.interrupt()
            try thread.join(200L)
            catch
              case _: InterruptedException =>
                Thread.currentThread().interrupt()
        }
    autoRegisterIfRuntimeCtx(sub, sink)

  def InputKeyFromSource[Msg](
    source: TerminalKeySource,
    msg: InputKey => Msg,
    onError: Throwable => Msg,
    sink: EventSink[Msg]
  ): Sub[Msg] =
    inputKeyFromSourceFactory(
      sourceFactory = () => source,
      closeUnstarted = () => { val _ = source.close() },
      msg = msg,
      onError = onError,
      sink = sink
    )

  /**
   * Publish a message when the terminal is resized.
   *
   * Prefers the backend's [[TerminalBackend.onResize]] signal when available
   * (e.g. SIGWINCH on Unix); falls back to polling at `millis` for backends
   * without signal support (notably the test virtual backend).
   *
   * The subscription publishes through `ctx.publish` and auto-registers for
   * cleanup on exit.
   *
   * @param millis Polling interval used only when the backend cannot deliver
   *               resize signals.
   * @param mkMsg  Function producing the resize message from `(width, height)`.
   */
  def TerminalResize[Msg](
    millis: Long,
    mkMsg: (Int, Int) => Msg,
    ctx: RuntimeCtx[Msg]
  ): Sub[Msg] =
    val sub = new Sub[Msg]:
      private val lock                                                               = new Object
      @volatile private var active                                                   = true
      @volatile private var scheduler: java.util.concurrent.ScheduledExecutorService = null
      @volatile private var handle: java.util.concurrent.ScheduledFuture[?]          = null
      @volatile private var unregister: () => Unit                                   = null
      @volatile private var w0                                                       = 0
      @volatile private var h0                                                       = 0

      private def maybePublish(): Unit =
        if active then
          val w = ctx.terminal.width
          val h = ctx.terminal.height
          if w != w0 || h != h0 then
            w0 = w
            h0 = h
            ctx.publish(Sub.messageOrError(mkMsg(w, h)))

      override def start(): Unit =
        lock.synchronized {
          if (scheduler == null && unregister == null) && active then
            w0 = ctx.terminal.width
            h0 = ctx.terminal.height
            ctx.terminal.onResize(() => maybePublish()) match
              case Some(unreg) =>
                unregister = unreg
              case None =>
                val s = Executors.newSingleThreadScheduledExecutor(ThreadUtils.newThreadFactory())
                scheduler = s
                handle = s.scheduleAtFixedRate(
                  () => maybePublish(),
                  0L,
                  millis,
                  TimeUnit.MILLISECONDS
                )
        }

      override def isActive: Boolean = active

      override def cancel(): Unit =
        lock.synchronized {
          active = false
          if unregister != null then
            try unregister()
            catch { case _: Throwable => () }
            unregister = null
          if handle != null then handle.cancel(true): Unit
          if scheduler != null then
            scheduler.shutdownNow(): Unit
            try scheduler.awaitTermination(200L, TimeUnit.MILLISECONDS): Unit
            catch
              case _: InterruptedException =>
                Thread.currentThread().interrupt()
        }
    ctx.registerSub(sub)

  /**
   * Create a keyboard-input subscription from an explicit [[java.io.Reader]].
   *
   * Prefer [[InputKey]] for apps using the runtime's terminal backend. This
   * form is mainly useful for tests and bespoke embeddings.
   */
  def InputKeyWithReader[Msg](
    msg: InputKey => Msg,
    onError: Throwable => Msg,
    sink: EventSink[Msg],
    reader: Reader
  ): Sub[Msg] =
    inputKeyFromSourceFactory(
      sourceFactory = () => ConsoleKeyPressSource(reader),
      closeUnstarted = () => { val _ = Try(reader.close()) },
      msg = msg,
      onError = onError,
      sink = sink
    )

  /**
   * Create a keyboard-input subscription using the terminal reader from the
   * runtime context. The idiomatic form for `TuiApp.init`:
   *
   * {{{
   * override def init(ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
   *   Model(
   *     input = Sub.InputKey(Msg.KeyPress.apply, Msg.KeyError.apply, ctx),
   *     ...
   *   ).tui
   * }}}
   */
  def InputKey[Msg](msg: InputKey => Msg, onError: Throwable => Msg, ctx: RuntimeCtx[Msg]): Sub[Msg] =
    inputKeyFromSourceFactory(
      sourceFactory = () => ConsoleKeyPressSource(ctx.terminal.reader),
      closeUnstarted = () => { val _ = Try(ctx.terminal.reader.close()) },
      msg = msg,
      onError = onError,
      sink = ctx
    )

/**
 * Sink that receives commands from subscriptions and other asynchronous
 * sources. The runtime implements this via [[CmdBus]].
 *
 * @note SPI. Custom implementations are only needed when replacing the
 *       default command bus.
 */
trait EventSink[Msg]:

  /** Publish a command to be processed by the runtime loop. Thread-safe. */
  def publish(cmd: Cmd[Msg]): Unit

  /**
   * Publish a timer tick. Separate from [[publish]] so [[Devtools.wrap]] can drop ticks while paused.
   *
   * `onTaken` must run once the tick no longer waits: the timer skips its ticks until then. A sink that cannot tell
   * runs it at once.
   */
  private[tui] def publishTick(cmd: Cmd[Msg], onTaken: () => Unit): Unit =
    publish(cmd)
    onTaken()

object RandomUtil:
  final class RandomSourceAtFixedRate[A, Msg](period: Long, next: () => A, toMsg: A => Msg):
    def asEventSource(sink: EventSink[Msg]): Sub[Msg] =
      val scheduler = Executors.newSingleThreadScheduledExecutor(ThreadUtils.newThreadFactory())
      scheduler.scheduleAtFixedRate(
        () => sink.publish(Sub.messageOrError(toMsg(next()))),
        0L,
        period,
        TimeUnit.MILLISECONDS
      )
      new Sub[Msg]:
        @volatile private var active = true
        def isActive: Boolean        = active
        def cancel(): Unit =
          scheduler.shutdownNow(): Unit
          try scheduler.awaitTermination(200L, TimeUnit.MILLISECONDS): Unit
          catch
            case _: InterruptedException =>
              Thread.currentThread().interrupt()
          active = false

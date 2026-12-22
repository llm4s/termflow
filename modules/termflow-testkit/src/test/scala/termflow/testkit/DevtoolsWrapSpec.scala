package termflow.tui

import org.scalatest.funsuite.AnyFunSuite
import termflow.testkit.TestRuntimeCtx
import termflow.testkit.TuiTestDriver
import termflow.tui.Devtools.*
import termflow.tui.KeyDecoder.InputKey
import termflow.tui.Tui.tui
import termflow.tui.TuiPrelude.*

import java.io.Reader
import java.io.StringReader
import java.io.StringWriter
import java.io.Writer
import scala.concurrent.Future

class DevtoolsWrapSpec extends AnyFunSuite:

  given Theme = Theme.dark

  // A minimal inner app to wrap.
  enum InnerMsg:
    case Inc, Dec, Reset
    case Key(k: InputKey)

  private def innerApp: TuiApp[Int, InnerMsg] = new TuiApp[Int, InnerMsg]:
    override def init(ctx: RuntimeCtx[InnerMsg]): Tui[Int, InnerMsg] =
      // Inner registers a Sub.InputKey — the wrapper should capture + not start it.
      Sub.InputKey[InnerMsg](InnerMsg.Key.apply, _ => InnerMsg.Reset, ctx)
      0.tui

    override def update(model: Int, msg: InnerMsg, ctx: RuntimeCtx[InnerMsg]): Tui[Int, InnerMsg] =
      msg match
        case InnerMsg.Inc    => (model + 1).tui
        case InnerMsg.Dec    => (model - 1).tui
        case InnerMsg.Reset  => 0.tui
        case InnerMsg.Key(_) => model.tui // ignore raw keys for this test

    override def view(model: Int): RootNode =
      RootNode(
        width = 20,
        height = 1,
        children = List(TextNode(1.x, 1.y, List(Text(s"count=$model", Style())))),
        input = None
      )

    override def toMsg(input: PromptLine): Result[InnerMsg] = Right(InnerMsg.Inc)

  private def driver(): TuiTestDriver[Wrapped[Int, InnerMsg], WrapMsg[InnerMsg]] =
    val wrapped = Devtools.wrap(innerApp, toInputMsg = InnerMsg.Key.apply, capacity = 20)
    val d       = TuiTestDriver(wrapped, width = 40, height = 12)
    d.init()
    d

  // --- initial state -------------------------------------------------------

  test("init starts in Live mode with a single initial snapshot"):
    val d = driver()
    assert(d.model.mode == WrapMode.Live)
    assert(d.model.inner == 0)
    assert(d.model.history.size == 1)
    assert(d.model.history.frames.head.msg.isEmpty, "initial frame has msg=None")
    assert(d.model.history.frames.head.model == 0)

  // --- recording in Live mode ---------------------------------------------

  test("inner transitions in Live mode are recorded into history"):
    val d = driver()
    d.send(WrapMsg.Inner(InnerMsg.Inc))
    d.send(WrapMsg.Inner(InnerMsg.Inc))
    d.send(WrapMsg.Inner(InnerMsg.Dec))
    assert(d.model.inner == 1)
    assert(d.model.history.size == 4, "1 snapshot + 3 recorded transitions")
    assert(d.model.history.latest.get.model == 1)
    assert(d.model.history.latest.get.msg.contains(InnerMsg.Dec))

  test("inner transitions do not run while in Inspect mode"):
    val d = driver()
    d.send(WrapMsg.Toggle)
    assert(d.model.mode == WrapMode.Inspect)
    d.send(WrapMsg.Inner(InnerMsg.Inc))
    assert(d.model.inner == 0, "inner update should be paused")
    // History size unchanged (still just the initial snapshot).
    assert(d.model.history.size == 1)

  // --- Key routing --------------------------------------------------------

  test("Live mode forwards Key messages to inner via toInputMsg"):
    val d = driver()
    d.send(WrapMsg.Key(InputKey.CharKey('x')))
    // The wrapped Key turns into InnerMsg.Key('x'), which inner.update
    // handles by ignoring — but the transition was recorded.
    assert(d.model.history.size == 2)
    val last = d.model.history.latest.get
    assert(last.msg.contains(InnerMsg.Key(InputKey.CharKey('x'))))

  test("Toggle hotkey Ctrl+G flips Live <-> Inspect"):
    val d = driver()
    d.send(WrapMsg.Key(InputKey.Ctrl('G')))
    assert(d.model.mode == WrapMode.Inspect)
    d.send(WrapMsg.Key(InputKey.Ctrl('G')))
    assert(d.model.mode == WrapMode.Live)

  test("Entering Inspect parks the cursor on the most recent frame"):
    val d = driver()
    (1 to 3).foreach(_ => d.send(WrapMsg.Inner(InnerMsg.Inc)))
    d.send(WrapMsg.Toggle)
    assert(d.model.mode == WrapMode.Inspect)
    assert(d.model.cursor == 3, s"history size is 4, cursor should park at 3; saw ${d.model.cursor}")

  // --- Inspect mode navigation --------------------------------------------

  test("ArrowUp in Inspect moves cursor backward"):
    val d = driver()
    (1 to 3).foreach(_ => d.send(WrapMsg.Inner(InnerMsg.Inc)))
    d.send(WrapMsg.Toggle) // cursor parks at 3
    d.send(WrapMsg.Key(InputKey.ArrowUp))
    assert(d.model.cursor == 2)

  test("Enter in Inspect rewinds inner model to the selected frame's model"):
    val d = driver()
    d.send(WrapMsg.Inner(InnerMsg.Inc)) // 1
    d.send(WrapMsg.Inner(InnerMsg.Inc)) // 2
    d.send(WrapMsg.Inner(InnerMsg.Inc)) // 3
    assert(d.model.inner == 3)
    d.send(WrapMsg.Toggle)
    // Move cursor back to frame at index 1 (the Inc that produced model=1).
    d.send(WrapMsg.Key(InputKey.ArrowUp)) // cursor=2
    d.send(WrapMsg.Key(InputKey.ArrowUp)) // cursor=1
    d.send(WrapMsg.Key(InputKey.Enter))
    assert(d.model.mode == WrapMode.Live, "rewind returns to Live")
    assert(d.model.inner == 1, "inner model restored from the selected frame")
    assert(d.model.history.size == 2, "history truncated to index 1 (size 2)")
    assert(d.model.history.latest.get.model == 1)

  test("Post-rewind transitions continue with fresh history indices"):
    val d = driver()
    d.send(WrapMsg.Inner(InnerMsg.Inc)) // 1
    d.send(WrapMsg.Inner(InnerMsg.Inc)) // 2
    d.send(WrapMsg.Toggle)
    d.send(WrapMsg.Key(InputKey.ArrowUp)) // cursor=1
    d.send(WrapMsg.Key(InputKey.Enter))   // rewind to 1
    assert(d.model.inner == 1)
    // A new transition after rewind should be recorded with nextIndex = 2.
    d.send(WrapMsg.Inner(InnerMsg.Dec)) // 0
    assert(d.model.history.latest.get.index == 2)
    assert(d.model.history.latest.get.model == 0)

  // --- view pass-through / takeover ---------------------------------------

  test("Live mode view is identical to inner.view"):
    val d = driver()
    d.send(WrapMsg.Inner(InnerMsg.Inc))
    val frame      = d.frame
    val innerRoot  = innerApp.view(1)
    val innerFrame = AnsiRenderer.buildFrame(innerRoot)
    assert(frame.width == innerFrame.width)
    assert(frame.height == innerFrame.height)
    val row0Frame = (0 until frame.width).map(c => frame.cells(0)(c).ch).mkString
    val row0Inner = (0 until innerFrame.width).map(c => innerFrame.cells(0)(c).ch).mkString
    assert(row0Frame == row0Inner)

  test("Inspect mode view shows the Devtools Panel instead of the inner view"):
    val d = driver()
    d.send(WrapMsg.Inner(InnerMsg.Inc))
    d.send(WrapMsg.Toggle)
    val frame = d.frame
    // Top row carries the Devtools title line.
    val row0 = (0 until frame.width).map(c => frame.cells(0)(c).ch).mkString
    assert(row0.contains("Devtools"))
    assert(row0.contains("Enter rewind"))
    assert(row0.contains("Ctrl+G"))
    // The count=N string from inner.view should NOT appear.
    val allChars = (0 until frame.height)
      .flatMap(r => (0 until frame.width).map(c => frame.cells(r)(c).ch))
      .mkString
    assert(!allChars.contains("count="), "inner view must be hidden in Inspect mode")

  // --- startup cmd propagation --------------------------------------------

  test("inner startup Cmd propagates through the wrapper"):
    // Use an inner app whose init returns Cmd.Exit — the wrapper should
    // propagate that as the outer startup cmd.
    val exitingInner: TuiApp[Int, InnerMsg] = new TuiApp[Int, InnerMsg]:
      override def init(ctx: RuntimeCtx[InnerMsg]): Tui[Int, InnerMsg]                          = Tui(0, Cmd.Exit)
      override def update(m: Int, msg: InnerMsg, ctx: RuntimeCtx[InnerMsg]): Tui[Int, InnerMsg] = m.tui
      override def view(m: Int): RootNode                     = RootNode(1, 1, List.empty, None)
      override def toMsg(input: PromptLine): Result[InnerMsg] = Right(InnerMsg.Inc)
    val wrapped = Devtools.wrap(exitingInner, toInputMsg = InnerMsg.Key.apply)
    val d       = TuiTestDriver(wrapped, width = 20, height = 4)
    d.init()
    assert(d.exited, "Cmd.Exit from inner init should terminate the wrapped app")

  // --- capacity ------------------------------------------------------------

  test("history capacity is honoured — older frames are evicted"):
    val wrapped = Devtools.wrap(innerApp, toInputMsg = InnerMsg.Key.apply, capacity = 3)
    val d       = TuiTestDriver(wrapped, width = 20, height = 4)
    d.init()
    // Initial snapshot + 5 Inc transitions = 6 frames, retained = 3.
    (1 to 5).foreach(_ => d.send(WrapMsg.Inner(InnerMsg.Inc)))
    assert(d.model.history.size == 3)
    // Oldest frames were evicted; at(0) / at(1) / at(2) now None.
    assert(d.model.history.at(0).isEmpty)
    assert(d.model.history.at(2).isEmpty)
    // The latest retained frames span 3..5 inclusive.
    assert(d.model.history.frames.map(_.index) == Vector(3, 4, 5))

  // --- inner sub forwarding -----------------------------------------------

  /** Test-only sub whose start/cancel flip flags and whose `fire` publishes on demand. */
  private class RecordingSub[Msg](sink: EventSink[Msg], onTick: () => Msg) extends Sub[Msg]:
    var started: Boolean           = false
    var cancelled: Boolean         = false
    override def isActive: Boolean = started && !cancelled
    override def cancel(): Unit    = cancelled = true
    override def start(): Unit     = started = true
    def fire(): Unit               = sink.publish(Cmd.GCmd(onTick()))

  /** Test-only input sub whose `start` flips a flag. */
  private class RecordingInputSub[Msg] extends Sub.InputSub[Msg]:
    var started: Boolean           = false
    override def isActive: Boolean = false
    override def cancel(): Unit    = ()
    override def start(): Unit     = started = true

  private def timerInner(subRef: RecordingSub[InnerMsg] => Unit): TuiApp[Int, InnerMsg] =
    new TuiApp[Int, InnerMsg]:
      override def init(ctx: RuntimeCtx[InnerMsg]): Tui[Int, InnerMsg] =
        val s = new RecordingSub[InnerMsg](ctx, () => InnerMsg.Inc)
        ctx.registerSub(s)
        subRef(s)
        0.tui
      override def update(m: Int, msg: InnerMsg, ctx: RuntimeCtx[InnerMsg]): Tui[Int, InnerMsg] =
        msg match
          case InnerMsg.Inc    => (m + 1).tui
          case InnerMsg.Dec    => (m - 1).tui
          case InnerMsg.Reset  => 0.tui
          case InnerMsg.Key(_) => m.tui
      override def view(m: Int): RootNode                     = RootNode(10, 1, List.empty, None)
      override def toMsg(input: PromptLine): Result[InnerMsg] = Right(InnerMsg.Inc)

  test("wrapper starts inner non-input subs (e.g. Sub.Every) during init"):
    var captured: RecordingSub[InnerMsg] = null
    val wrapped                          = Devtools.wrap(timerInner(s => captured = s), toInputMsg = InnerMsg.Key.apply)
    val d                                = TuiTestDriver(wrapped, width = 20, height = 4)
    d.init()
    assert(captured != null)
    assert(captured.started, "wrapper should call start() on inner non-input subs")
    assert(!captured.cancelled)

  test("inner non-input sub ticks flow through as WrapMsg.Inner while Live"):
    var captured: RecordingSub[InnerMsg] = null
    val wrapped                          = Devtools.wrap(timerInner(s => captured = s), toInputMsg = InnerMsg.Key.apply)
    val d                                = TuiTestDriver(wrapped, width = 20, height = 4)
    d.init()
    assert(d.model.inner == 0)
    captured.fire() // queues Cmd.GCmd(WrapMsg.Inner(Inc)) on the real ctx
    // Force a drain via a no-op message (KeyError is ignored by update).
    d.send(WrapMsg.KeyError(new RuntimeException("drain")))
    assert(d.model.inner == 1, "timer tick should have advanced the inner model")
    // And it was recorded into history just like any other transition.
    assert(d.model.history.size == 2)
    assert(d.model.history.latest.get.msg.contains(InnerMsg.Inc))

  test("inner non-input sub messages do not reach the inner app while in Inspect mode"):
    var captured: RecordingSub[InnerMsg] = null
    val wrapped                          = Devtools.wrap(timerInner(s => captured = s), toInputMsg = InnerMsg.Key.apply)
    val d                                = TuiTestDriver(wrapped, width = 20, height = 4)
    d.init()
    d.send(WrapMsg.Inner(InnerMsg.Inc)) // model=1
    d.send(WrapMsg.Toggle)              // enter Inspect
    captured.fire()                     // queues an Inc — but mode is Inspect
    d.send(WrapMsg.KeyError(new RuntimeException("drain")))
    assert(d.model.inner == 1, "ticks during Inspect must not advance the model")
    assert(d.model.history.size == 2, "no new history frame while Inspect paused")

  test("real ctx cancellation propagates to the inner non-input sub"):
    var captured: RecordingSub[InnerMsg] = null
    val wrapped                          = Devtools.wrap(timerInner(s => captured = s), toInputMsg = InnerMsg.Key.apply)
    val d                                = TuiTestDriver(wrapped, width = 20, height = 4)
    d.init()
    assert(!captured.cancelled)
    d.ctx.cancelSubs()
    assert(captured.cancelled, "cancelling via real ctx should cancel the adapted inner sub")

  test("inner Sub.InputSub is captured but never started"):
    val probe = new RecordingInputSub[InnerMsg]
    val inputInner: TuiApp[Int, InnerMsg] = new TuiApp[Int, InnerMsg]:
      override def init(ctx: RuntimeCtx[InnerMsg]): Tui[Int, InnerMsg] =
        ctx.registerSub(probe)
        0.tui
      override def update(m: Int, msg: InnerMsg, ctx: RuntimeCtx[InnerMsg]): Tui[Int, InnerMsg] = m.tui
      override def view(m: Int): RootNode                     = RootNode(10, 1, List.empty, None)
      override def toMsg(input: PromptLine): Result[InnerMsg] = Right(InnerMsg.Inc)

    val wrapped = Devtools.wrap(inputInner, toInputMsg = InnerMsg.Key.apply)
    val d       = TuiTestDriver(wrapped, width = 20, height = 4)
    d.init()
    assert(!probe.started, "wrapper must NOT start an inner Sub.InputSub")
    // And the real ctx should have exactly one registered sub: the wrapper's own
    // Sub.InputKey. The inner's InputSub is captured-not-forwarded.
    assert(d.ctx.registeredSubs.size == 1)

  // --- messages that arrive while paused ----------------------------------

  enum LoadMsg:
    case Load, Boom, Tick
    case Loaded(n: Int)
    case Key(k: InputKey)

  /** Model is a log of applied messages, so tests can check what arrived and in which order. */
  private class LoadingApp(onInit: RuntimeCtx[LoadMsg] => Unit = _ => ()) extends TuiApp[Vector[LoadMsg], LoadMsg]:
    override def init(ctx: RuntimeCtx[LoadMsg]): Tui[Vector[LoadMsg], LoadMsg] =
      onInit(ctx)
      Vector.empty.tui
    override def update(
      m: Vector[LoadMsg],
      msg: LoadMsg,
      ctx: RuntimeCtx[LoadMsg]
    ): Tui[Vector[LoadMsg], LoadMsg] =
      msg match
        case LoadMsg.Load => Tui(m :+ msg, Cmd.FCmd(Future.successful(7), n => Cmd.GCmd(LoadMsg.Loaded(n))))
        case LoadMsg.Boom => throw new RuntimeException("boom")
        case _            => (m :+ msg).tui
    override def view(m: Vector[LoadMsg]): RootNode        = RootNode(10, 1, List.empty, None)
    override def toMsg(input: PromptLine): Result[LoadMsg] = Right(LoadMsg.Load)

  private def loadingDriver(
    onInit: RuntimeCtx[LoadMsg] => Unit = _ => ()
  ): TuiTestDriver[Wrapped[Vector[LoadMsg], LoadMsg], WrapMsg[LoadMsg]] =
    val d = TuiTestDriver(Devtools.wrap(LoadingApp(onInit), toInputMsg = LoadMsg.Key.apply), width = 40, height = 12)
    d.init()
    d

  private def drain(d: TuiTestDriver[?, WrapMsg[LoadMsg]]): Unit =
    d.send(WrapMsg.KeyError(new RuntimeException("drain")))

  test("an FCmd result that arrives while paused is applied on resume"):
    val d = loadingDriver()
    // Pause while the request is in flight: the pause is already queued when its result arrives.
    d.ctx.publish(Cmd.GCmd(WrapMsg.Toggle))
    d.send(WrapMsg.Inner(LoadMsg.Load))
    assert(d.model.mode == WrapMode.Inspect)
    assert(d.model.inner == Vector(LoadMsg.Load))
    d.send(WrapMsg.Toggle)
    assert(d.model.mode == WrapMode.Live)
    assert(d.model.inner == Vector(LoadMsg.Load, LoadMsg.Loaded(7)))
    assert(d.model.history.latest.get.msg.contains(LoadMsg.Loaded(7)))

  test("messages held while paused are applied once, in order, without the panel's keys"):
    val d = loadingDriver()
    d.send(WrapMsg.Toggle)
    d.send(WrapMsg.Inner(LoadMsg.Loaded(1)))
    d.send(WrapMsg.Key(InputKey.ArrowUp))
    d.send(WrapMsg.Key(InputKey.Mouse(MouseEvent.Move(1, 1, KeyDecoder.Modifiers()))))
    d.send(WrapMsg.Inner(LoadMsg.Loaded(2)))
    d.send(WrapMsg.Key(InputKey.Ctrl('G')))
    assert(d.model.inner == Vector(LoadMsg.Loaded(1), LoadMsg.Loaded(2)))
    d.send(WrapMsg.Toggle)
    d.send(WrapMsg.Toggle)
    assert(d.model.inner == Vector(LoadMsg.Loaded(1), LoadMsg.Loaded(2)))

  test("rewinding applies held messages to the selected frame's model"):
    val d = loadingDriver()
    d.send(WrapMsg.Inner(LoadMsg.Loaded(1)))
    d.send(WrapMsg.Inner(LoadMsg.Loaded(2)))
    d.send(WrapMsg.Toggle)
    d.send(WrapMsg.Inner(LoadMsg.Loaded(3)))
    d.send(WrapMsg.Key(InputKey.ArrowUp))
    d.send(WrapMsg.Key(InputKey.Enter))
    assert(d.model.mode == WrapMode.Live)
    assert(d.model.inner == Vector(LoadMsg.Loaded(1), LoadMsg.Loaded(3)))
    assert(d.model.history.frames.map(_.index) == Vector(0, 1, 2))

  test("a held message that throws shows an error and does not block resuming"):
    val d = loadingDriver()
    d.send(WrapMsg.Toggle)
    d.send(WrapMsg.Inner(LoadMsg.Boom))
    d.send(WrapMsg.Inner(LoadMsg.Loaded(1)))
    d.send(WrapMsg.Toggle)
    assert(d.model.mode == WrapMode.Live)
    assert(d.model.inner == Vector(LoadMsg.Loaded(1)))
    assert(d.observedErrors.size == 1)

  test("advanceTime drives a wrapped app's Sub.Every in virtual time"):
    var timer: Sub[LoadMsg] = Sub.NoSub
    val seen                = Vector.newBuilder[Long]
    val d = loadingDriver { ctx =>
      timer = Sub.Every(100L, () => { seen += ctx.clock.instant().toEpochMilli; LoadMsg.Tick }, ctx)
    }
    d.advanceTime(99L)
    assert(d.model.inner.isEmpty, "the first tick comes one period after registration")
    d.advanceTime(201L)
    assert(d.model.inner == Vector.fill(3)(LoadMsg.Tick))
    assert(seen.result() == Vector(100L, 200L, 300L))
    timer.cancel()
    d.advanceTime(500L)
    assert(d.model.inner.size == 3)

  test("cancelling through the real ctx stops a wrapped app's Sub.Every"):
    val d = loadingDriver(ctx => Sub.Every(100L, () => LoadMsg.Tick, ctx): Unit)
    d.advanceTime(100L)
    d.ctx.cancelSubs()
    d.advanceTime(500L)
    assert(d.model.inner == Vector(LoadMsg.Tick))

  test("Sub.Every ticks that fire while paused are not replayed"):
    var fired = 0
    val d     = loadingDriver(ctx => Sub.Every(100L, () => { fired += 1; LoadMsg.Tick }, ctx): Unit)
    d.advanceTime(100L)
    d.send(WrapMsg.Toggle)
    d.advanceTime(500L)
    assert(fired == 6)
    d.send(WrapMsg.Toggle)
    assert(d.model.inner == Vector(LoadMsg.Tick))
    d.advanceTime(100L)
    assert(d.model.inner == Vector(LoadMsg.Tick, LoadMsg.Tick), "the timer carries on in Live")

  test("messages published by a background source while paused are held up to a limit"):
    var inner: RuntimeCtx[LoadMsg] = null
    val d                          = loadingDriver(ctx => inner = ctx)
    d.send(WrapMsg.Toggle)
    (1 to 5000).foreach(n => inner.publish(Cmd.GCmd(LoadMsg.Loaded(n))))
    drain(d)
    d.send(WrapMsg.Inner(LoadMsg.Loaded(-1))) // a command result still gets through
    d.send(WrapMsg.Toggle)
    assert(d.model.inner == (1 to 1000).map(LoadMsg.Loaded(_)).toVector :+ LoadMsg.Loaded(-1))
    inner.publish(Cmd.GCmd(LoadMsg.Loaded(0)))
    drain(d)
    assert(d.model.inner.last == LoadMsg.Loaded(0), "the limit applies only while paused")

  // --- terminal ------------------------------------------------------------

  test("the inner app sees the real terminal's capabilities"):
    val real = Capabilities.default.copy(mouse = !Capabilities.default.mouse)
    val terminal = new TerminalBackend:
      override def reader: Reader             = new StringReader("")
      override def writer: Writer             = new StringWriter()
      override def width: Int                 = 40
      override def height: Int                = 12
      override def close(): Unit              = ()
      override def capabilities: Capabilities = real
    var seen: Option[Capabilities] = None
    val app = Devtools.wrap(LoadingApp(ctx => seen = Some(ctx.terminal.capabilities)), toInputMsg = LoadMsg.Key.apply)
    new TuiTestDriver(app, new TestRuntimeCtx[WrapMsg[LoadMsg]](terminal, TestRuntimeCtx.TestConfig)).init()
    assert(seen.contains(real))

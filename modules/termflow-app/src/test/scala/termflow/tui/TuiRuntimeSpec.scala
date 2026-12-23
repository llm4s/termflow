package termflow.tui

import org.scalatest.funsuite.AnyFunSuite
import termflow.tui.TuiPrelude.*
import termflow.tui.TuiRuntime.given

import java.io.ByteArrayOutputStream
import java.io.PrintStream
import java.io.Reader
import java.io.StringReader
import java.io.StringWriter
import java.nio.file.Files
import java.nio.file.Path
import java.util.concurrent.atomic.AtomicBoolean
import java.util.concurrent.atomic.AtomicReference
import scala.concurrent.Await
import scala.concurrent.Future
import scala.concurrent.duration.*

class TuiRuntimeSpec extends AnyFunSuite:
  private val TestConfig =
    TermFlowConfig(
      logging = LoggingConfig(LogPath(Path.of("target", "termflow-test.log"))),
      metrics = MetricsConfig(enabled = false)
    )

  final private class TestTerminalBackend extends TerminalBackend:
    val out                     = new StringWriter()
    override def reader: Reader = new StringReader("")
    override def writer         = out
    override def width: Int     = 80
    override def height: Int    = 24
    override def close(): Unit  = ()

  final private class TrackingTerminalBackend extends TerminalBackend:
    val closed                  = new AtomicBoolean(false)
    val out                     = new StringWriter()
    override def reader: Reader = new StringReader("")
    override def writer         = out
    override def width: Int     = 80
    override def height: Int    = 24
    override def close(): Unit  = closed.set(true)

  final private class NoopRenderer extends TuiRenderer:
    override def render(
      textNode: RootNode,
      err: Option[TermFlowError],
      terminal: TerminalBackend,
      renderMetrics: RenderMetrics
    ): Unit = ()

  test("TuiRuntime handles FCmd completion and exits"):
    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        Tui(
          model = 0,
          cmd = Cmd.FCmd(
            task = Future.successful(1),
            toCmd = _ => Cmd.Exit,
            onEnqueue = None
          )
        )

      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)

      override def view(model: Int): RootNode = RootNode(80, 24, children = List.empty, input = None)

      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    Console.withOut(new PrintStream(new ByteArrayOutputStream())):
      TuiRuntime.run(
        app = App,
        renderer = new NoopRenderer,
        terminalBackend = new TestTerminalBackend,
        config = TestConfig
      )

    succeed

  test("LocalCmdBus.cancelAllSubscriptions continues when one cancel throws"):
    val bus = new LocalCmdBus[Unit](new TestTerminalBackend, TestConfig)

    val called = new AtomicBoolean(false)
    bus.registerSub(new Sub[Unit]:
      override def isActive: Boolean = true
      override def cancel(): Unit    = throw new RuntimeException("boom")
    )
    bus.registerSub(new Sub[Unit]:
      override def isActive: Boolean = true
      override def cancel(): Unit    = called.set(true)
    )

    bus.cancelAllSubscriptions()
    assert(called.get())

  test("LocalCmdBus drops inactive subscriptions, cancelling them once more, and keeps the active ones"):
    final class CountingSub extends Sub[Unit]:
      var active                     = false
      var cancels                    = 0
      override def start(): Unit     = active = true
      override def isActive: Boolean = active
      override def cancel(): Unit    = cancels += 1
    val bus                        = new LocalCmdBus[Unit](new TestTerminalBackend, TestConfig)
    val subs                       = List.fill(3)(new CountingSub)
    val List(ended, running, last) = subs: @unchecked
    bus.registerSub(ended)
    bus.registerSub(running)
    ended.active = false // as after the end of input: its source still has to be closed
    bus.registerSub(last)
    assert(subs.map(_.cancels) == List(1, 0, 0))
    bus.cancelAllSubscriptions()
    assert(subs.map(_.cancels) == List(1, 1, 1))

  test("unexpectedMessage falls back to exception class when message is null or blank"):
    val nullMessageEx = new RuntimeException(null: String)
    assert(TuiRuntime.unexpectedMessage(nullMessageEx) == "RuntimeException")

    val blankMessageEx = new IllegalStateException("   ")
    assert(TuiRuntime.unexpectedMessage(blankMessageEx) == "IllegalStateException")

    val messageEx = new IllegalArgumentException("boom")
    assert(TuiRuntime.unexpectedMessage(messageEx) == "boom")

  test("startupFailureText keeps line breaks but drops other control characters"):
    val err = new RuntimeException("bad\u001b]0;t\u0007\r\n  - key\u009b")
    val nl  = System.lineSeparator()
    assert(TuiRuntime.startupFailureText(err) == s"TermFlow startup failed: bad]0;t$nl  - key$nl")

  test("runtime shutdown closes terminal backend and omits goodbye text"):
    val backend = new TrackingTerminalBackend

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit]                          = Tui(model = 0, cmd = Cmd.Exit)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    TuiRuntime.run(
      app = App,
      renderer = new NoopRenderer,
      terminalBackend = backend,
      config = TestConfig
    )

    assert(backend.closed.get())
    assert(!backend.out.toString.contains("Goodbye from TermFlow!"))

  test("TuiRuntime executes FCmd failure path and surfaces fallback unexpected message"):
    final class StopRuntime extends RuntimeException("stop-runtime")

    val seenErr = new AtomicReference[Option[TermFlowError]](None)

    val renderer = new TuiRenderer:
      override def render(
        textNode: RootNode,
        err: Option[TermFlowError],
        terminal: TerminalBackend,
        renderMetrics: RenderMetrics
      ): Unit =
        err.foreach { e =>
          seenErr.set(Some(e))
          throw new StopRuntime
        }

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        Tui(
          model = 0,
          cmd = Cmd.FCmd(
            task = Future.failed(new RuntimeException(null: String)),
            toCmd = _ => Cmd.Exit,
            onEnqueue = None
          )
        )

      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val backend = new TestTerminalBackend
    intercept[StopRuntime]:
      TuiRuntime.run(
        app = App,
        renderer = renderer,
        terminalBackend = backend,
        config = TestConfig
      )

    assert(
      seenErr.get().contains(TermFlowError.Unexpected("RuntimeException", Some(new RuntimeException(null: String))))
        || seenErr.get().exists {
          case TermFlowError.Unexpected(msg, Some(_: RuntimeException)) => msg == "RuntimeException"
          case _                                                        => false
        }
    )

  test("TuiRuntime surfaces an error when the FCmd success mapper throws"):
    final class StopRuntime extends RuntimeException("stop-runtime")

    val seenErr = new AtomicReference[Option[TermFlowError]](None)

    val renderer = new TuiRenderer:
      override def render(
        textNode: RootNode,
        err: Option[TermFlowError],
        terminal: TerminalBackend,
        renderMetrics: RenderMetrics
      ): Unit =
        err.foreach { e =>
          seenErr.set(Some(e))
          throw new StopRuntime
        }

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        Tui(
          model = 0,
          // The Future succeeds, but the success mapper blows up. Without the
          // guard this throws on the execution-context thread and the runtime
          // never sees either the intended command or an error.
          cmd = Cmd.FCmd(
            task = Future.successful(()),
            toCmd = _ => throw new RuntimeException("mapper-boom"),
            onEnqueue = None
          )
        )

      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val backend = new TestTerminalBackend
    intercept[StopRuntime]:
      TuiRuntime.run(
        app = App,
        renderer = renderer,
        terminalBackend = backend,
        config = TestConfig
      )

    assert(seenErr.get().exists {
      case TermFlowError.Unexpected(msg, Some(_: RuntimeException)) => msg == "mapper-boom"
      case _                                                        => false
    })

  test("TuiRuntime dispatches GCmd and runs onEnqueue follow-up before completion"):
    enum Msg:
      case Step, Done

    val log = new java.util.concurrent.atomic.AtomicReference[List[Msg]](Nil)

    object App extends TuiApp[Int, Msg]:
      override def init(ctx: RuntimeCtx[Msg]): Tui[Int, Msg] =
        Tui(model = 0, cmd = Cmd.GCmd(Msg.Step))

      override def update(model: Int, msg: Msg, ctx: RuntimeCtx[Msg]): Tui[Int, Msg] =
        log.updateAndGet(prev => msg :: prev): Unit
        msg match
          case Msg.Step =>
            // Schedule a Future that resolves to Done; supply onEnqueue so the
            // runtime publishes a synchronous GCmd in addition to the Future
            // result. Both together exercise the FCmd onEnqueue Some branch.
            Tui(
              model = model + 1,
              cmd = Cmd.FCmd(
                task = Future.successful(()),
                toCmd = _ => Cmd.GCmd(Msg.Done),
                onEnqueue = Some(Msg.Step)
              )
            )
          case Msg.Done => Tui(model + 10, Cmd.Exit)

      override def view(model: Int): RootNode            = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Msg] = Right(Msg.Step)

    Console.withOut(new PrintStream(new ByteArrayOutputStream())):
      TuiRuntime.run(
        app = App,
        renderer = new NoopRenderer,
        terminalBackend = new TestTerminalBackend,
        config = TestConfig
      )

    val seen = log.get().reverse
    // We expect at least: initial Step, the onEnqueue-published Step, and Done.
    assert(seen.contains(Msg.Step))
    assert(seen.contains(Msg.Done))

  test("a resize repaints the whole screen, even at an unchanged size and without Sub.TerminalResize"):
    val frames   = new java.util.concurrent.CopyOnWriteArrayList[String]()
    val repaints = new java.util.concurrent.CountDownLatch(2)

    // Shrinks and grows back as soon as the first frame is drawn.
    object Backend extends TerminalBackend:
      private var listener: Option[() => Unit] = None
      override def reader: Reader              = new StringReader("")
      override def writer                      = new StringWriter()
      override def width: Int                  = 80
      override def height: Int                 = 24
      override def close(): Unit               = ()
      override def onResize(l: () => Unit): Option[() => Unit] =
        listener = Some(l)
        Some(() => listener = None)
      def hasListener: Boolean = listener.nonEmpty
      override def write(text: String): Unit =
        if text.contains("hello") then
          frames.add(text)
          repaints.countDown()
          if frames.size == 1 then listener.foreach(_())

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        // Exit is only published once both frames are drawn, or on timeout.
        val stopper = new Thread(() =>
          repaints.await(2, java.util.concurrent.TimeUnit.SECONDS): Unit
          ctx.publish(Cmd.Exit)
        )
        stopper.setDaemon(true)
        stopper.start()
        Tui(0)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)
      override def view(model: Int): RootNode =
        RootNode(80, 24, List(TextNode(1.x, 1.y, List(Text("hello", Style())))), input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    TuiRuntime.run(App, SimpleANSIRenderer(), Backend, TestConfig)

    assert(frames.size == 2)
    assert(frames.get(1).startsWith(ANSI.clearScreen))
    assert(!Backend.hasListener)

  test("TuiRuntime forwards Cmd.RequestAttention and Cmd.Notify to the backend"):
    final class CapturingBackend extends TerminalBackend:
      val out                     = new StringWriter()
      val attentionCalls          = new java.util.concurrent.atomic.AtomicInteger(0)
      val notifyCalls             = new java.util.concurrent.atomic.AtomicInteger(0)
      override def reader: Reader = new StringReader("")
      override def writer         = out
      override def width: Int     = 80
      override def height: Int    = 24
      override def close(): Unit  = ()
      override def requestAttention(): Unit =
        attentionCalls.incrementAndGet(): Unit
      override def notify(title: String, body: String): Unit =
        notifyCalls.incrementAndGet(): Unit

    object App extends TuiApp[Int, Int]:
      override def init(ctx: RuntimeCtx[Int]): Tui[Int, Int] =
        // Publish RequestAttention and Notify directly via the bus so the
        // runtime processes them; chain a final GCmd that triggers Exit.
        ctx.publish(Cmd.RequestAttention)
        ctx.publish(Cmd.Notify("Build", "done"))
        ctx.publish(Cmd.GCmd(1))
        Tui(0, Cmd.NoCmd)
      override def update(model: Int, msg: Int, ctx: RuntimeCtx[Int]): Tui[Int, Int] =
        Tui(model, Cmd.Exit)

      override def view(model: Int): RootNode            = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Int] = Right(0)

    val backend = new CapturingBackend
    Console.withOut(new PrintStream(new ByteArrayOutputStream())):
      TuiRuntime.run(
        app = App,
        renderer = new NoopRenderer,
        terminalBackend = backend,
        config = TestConfig
      )

    assert(backend.attentionCalls.get() >= 1, "RequestAttention should reach the backend")
    assert(backend.notifyCalls.get() >= 1, "Notify should reach the backend")

  List[(String, Cmd[Unit])](
    "RequestAttention"       -> Cmd.RequestAttention,
    "Notify"                 -> Cmd.Notify("Build", "done"),
    "NoCmd"                  -> Cmd.NoCmd,
    "TermFlowErrorCmd"       -> Cmd.TermFlowErrorCmd(TermFlowError.Unexpected("boom")),
    "GCmd"                   -> Cmd.GCmd(()),
    "FCmd without onEnqueue" -> Cmd.FCmd(Future.never, (_: Unit) => Cmd.NoCmd, onEnqueue = None),
    "FCmd with onEnqueue"    -> Cmd.FCmd(Future.never, (_: Unit) => Cmd.NoCmd, onEnqueue = Some(()))
  ).foreach { (name, cmd) =>
    test(s"a model returned with $name is drawn without waiting for another command"):
      val drawn = new java.util.concurrent.CountDownLatch(1)

      object App extends TuiApp[Int, Unit]:
        override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
          // Exit is only published once the new model is drawn, or on timeout.
          val stopper = new Thread(() =>
            drawn.await(2, java.util.concurrent.TimeUnit.SECONDS): Unit
            ctx.publish(Cmd.Exit)
          )
          stopper.setDaemon(true)
          stopper.start()
          Tui(0, Cmd.GCmd(()))
        override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
          if model == 0 then Tui(1, cmd) else Tui(model)
        override def view(model: Int): RootNode =
          if model == 1 then drawn.countDown()
          RootNode(80, 24, children = List.empty, input = None)
        override def toMsg(input: PromptLine): Result[Unit] = Right(())

      TuiRuntime.run(
        app = App,
        renderer = new NoopRenderer,
        terminalBackend = new TestTerminalBackend,
        config = TestConfig
      )

      assert(drawn.getCount == 0, s"the model returned with $name was never drawn")
  }

  test("runtime restores cursor and exits alt buffer when render is interrupted"):
    final class StopRuntime extends RuntimeException("stop-runtime")

    val renderer = new TuiRenderer:
      override def render(
        textNode: RootNode,
        err: Option[TermFlowError],
        terminal: TerminalBackend,
        renderMetrics: RenderMetrics
      ): Unit =
        throw new StopRuntime

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model = 0, cmd = Cmd.NoCmd)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val backend = new TestTerminalBackend
    intercept[StopRuntime]:
      TuiRuntime.run(
        app = App,
        renderer = renderer,
        terminalBackend = backend,
        config = TestConfig
      )

    val printed = backend.out.toString
    assert(printed.contains(ANSI.showCursor))
    assert(printed.contains(ANSI.exitAltBuffer))

  test("runtime enables and disables bracketed paste when the backend supports it"):
    final class StopRuntime extends RuntimeException("stop-runtime")

    final class PasteCapableBackend extends TerminalBackend:
      val out                     = new StringWriter()
      override def reader: Reader = new StringReader("")
      override def writer         = out
      override def width: Int     = 80
      override def height: Int    = 24
      override def close(): Unit  = ()
      override def capabilities: Capabilities =
        Capabilities.default.copy(bracketedPaste = true)

    val renderer = new TuiRenderer:
      override def render(
        textNode: RootNode,
        err: Option[TermFlowError],
        terminal: TerminalBackend,
        renderMetrics: RenderMetrics
      ): Unit = throw new StopRuntime

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model = 0, cmd = Cmd.NoCmd)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val backend = new PasteCapableBackend
    intercept[StopRuntime]:
      TuiRuntime.run(app = App, renderer = renderer, terminalBackend = backend, config = TestConfig)

    val printed = backend.out.toString
    assert(printed.contains(ANSI.enableBracketedPaste))
    assert(printed.contains(ANSI.disableBracketedPaste))

  test("runtime enables and disables mouse mode when the backend supports it and config allows it"):
    final class StopRuntime extends RuntimeException("stop-runtime")

    final class MouseCapableBackend extends TerminalBackend:
      val out                     = new StringWriter()
      override def reader: Reader = new StringReader("")
      override def writer         = out
      override def width: Int     = 80
      override def height: Int    = 24
      override def close(): Unit  = ()
      override def capabilities: Capabilities =
        Capabilities.default.copy(mouse = true)

    val renderer = new TuiRenderer:
      override def render(
        textNode: RootNode,
        err: Option[TermFlowError],
        terminal: TerminalBackend,
        renderMetrics: RenderMetrics
      ): Unit = throw new StopRuntime

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model = 0, cmd = Cmd.NoCmd)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val backend = new MouseCapableBackend
    intercept[StopRuntime]:
      TuiRuntime.run(app = App, renderer = renderer, terminalBackend = backend, config = TestConfig)

    val printed = backend.out.toString
    assert(printed.contains(ANSI.enableMouse))
    assert(printed.contains(ANSI.disableMouse))

    val mouseOff = new MouseCapableBackend
    intercept[StopRuntime]:
      TuiRuntime.run(App, renderer, mouseOff, TestConfig.copy(mouse = MouseConfig(enabled = false)))
    assert(!mouseOff.out.toString.contains(ANSI.enableMouse))

  test("runtime omits bracketed-paste setup when backend does not support it"):
    final class StopRuntime extends RuntimeException("stop-runtime")

    final class NoPasteBackend extends TerminalBackend:
      val out                     = new StringWriter()
      override def reader: Reader = new StringReader("")
      override def writer         = out
      override def width: Int     = 80
      override def height: Int    = 24
      override def close(): Unit  = ()
      override def capabilities: Capabilities =
        Capabilities.default.copy(bracketedPaste = false)

    val renderer = new TuiRenderer:
      override def render(
        textNode: RootNode,
        err: Option[TermFlowError],
        terminal: TerminalBackend,
        renderMetrics: RenderMetrics
      ): Unit = throw new StopRuntime

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model = 0, cmd = Cmd.NoCmd)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val backend = new NoPasteBackend
    intercept[StopRuntime]:
      TuiRuntime.run(app = App, renderer = renderer, terminalBackend = backend, config = TestConfig)

    val printed = backend.out.toString
    assert(!printed.contains(ANSI.enableBracketedPaste))
    assert(!printed.contains(ANSI.disableBracketedPaste))

  final private class CapturingRenderer(onError: TermFlowError => Unit) extends TuiRenderer:
    override def render(
      textNode: RootNode,
      err: Option[TermFlowError],
      terminal: TerminalBackend,
      renderMetrics: RenderMetrics
    ): Unit = err.foreach(onError)

  test("a throwing update is surfaced as an error banner without crashing the loop"):
    val captured = new AtomicReference[Option[TermFlowError]](None)
    val done     = scala.concurrent.Promise[Unit]()

    object App extends TuiApp[Int, Unit]:
      // onEnqueue = Some(()) publishes a GCmd(()) (which throws in update);
      // the future, completed once the error banner renders, drives Exit.
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        Tui(0, Cmd.FCmd(done.future, _ => Cmd.Exit, onEnqueue = Some(())))
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        throw new RuntimeException("update boom")
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val renderer = new CapturingRenderer(err =>
      if captured.get().isEmpty then
        captured.set(Some(err))
        done.trySuccess(()): Unit
    )
    Console.withOut(new PrintStream(new ByteArrayOutputStream())):
      TuiRuntime.run(app = App, renderer = renderer, terminalBackend = new TestTerminalBackend, config = TestConfig)
    assert(captured.get().nonEmpty, "a throwing update should surface a TermFlowError")

  test("a throwing view falls back to an error banner instead of crashing"):
    val captured = new AtomicReference[Option[TermFlowError]](None)
    val done     = scala.concurrent.Promise[Unit]()

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        Tui(0, Cmd.FCmd(done.future, _ => Cmd.Exit, onEnqueue = None))
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)
      override def view(model: Int): RootNode             = throw new RuntimeException("view boom")
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val renderer = new CapturingRenderer(err =>
      if captured.get().isEmpty then
        captured.set(Some(err))
        done.trySuccess(()): Unit
    )
    Console.withOut(new PrintStream(new ByteArrayOutputStream())):
      TuiRuntime.run(app = App, renderer = renderer, terminalBackend = new TestTerminalBackend, config = TestConfig)
    assert(captured.get().nonEmpty, "a throwing view should surface a TermFlowError")

  test("a failing FCmd Future surfaces as a TermFlowError without crashing the loop"):
    val captured = new AtomicReference[Option[TermFlowError]](None)
    val done     = scala.concurrent.Promise[Unit]()

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        // A second FCmd, completed once the error banner renders, drives Exit;
        // the primary FCmd's Future fails and must surface as a TermFlowError
        // rather than dying silently on the execution context.
        ctx.publish(Cmd.FCmd(done.future, _ => Cmd.Exit, onEnqueue = None))
        Tui(0, Cmd.FCmd(Future.failed(new RuntimeException("future boom")), _ => Cmd.NoCmd, onEnqueue = None))
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] = Tui(model)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val renderer = new CapturingRenderer(err =>
      if captured.get().isEmpty then
        captured.set(Some(err))
        done.trySuccess(()): Unit
    )
    Console.withOut(new PrintStream(new ByteArrayOutputStream())):
      TuiRuntime.run(app = App, renderer = renderer, terminalBackend = new TestTerminalBackend, config = TestConfig)

    assert(
      captured.get().exists {
        case TermFlowError.Unexpected(msg, Some(_: RuntimeException)) => msg == "future boom"
        case _                                                        => false
      },
      s"a failing FCmd Future should surface as TermFlowError.Unexpected; saw ${captured.get()}"
    )

  /** Runs an app until its first banner is drawn, then exits it through a command, so returning proves the loop survived. */
  private def bannerOf(
    logPath: Path,
    cmd: Cmd[Unit] = Cmd.NoCmd,
    onUpdate: () => Unit = () => (),
    onView: () => Unit = () => ()
  ): TermFlowError =
    val banner = scala.concurrent.Promise[TermFlowError]()

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        ctx.publish(Cmd.FCmd(banner.future, _ => Cmd.Exit, onEnqueue = None))
        Tui(0, cmd)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        onUpdate()
        Tui(model)
      override def view(model: Int): RootNode =
        onView()
        RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    runLoggingTo(logPath, App, new CapturingRenderer(err => banner.trySuccess(err): Unit))
    Await.result(banner.future, 10.seconds)

  private def runLoggingTo(logPath: Path, app: TuiApp[Int, Unit], renderer: TuiRenderer): Unit =
    val config = TestConfig.copy(logging = LoggingConfig(LogPath(logPath)))
    Await.result(Future(TuiRuntime.run(app, renderer, new TestTerminalBackend, config)), 10.seconds)

  private def newLogPath(): Path = Files.createTempDirectory("termflow-errors").resolve("termflow.log")

  private def logEntries(log: String): Int = log.linesIterator.count(_.contains("[ERROR]"))

  private def boom(): Nothing = throw new IllegalStateException("kaboom")

  List[(String, Path => TermFlowError)](
    "a throwing update"      -> (bannerOf(_, cmd = Cmd.GCmd(()), onUpdate = () => boom())),
    "a throwing FCmd mapper" -> (bannerOf(_, cmd = Cmd.FCmd(Future.successful(1), _ => boom(), None))),
    "a failed FCmd Future"   -> (bannerOf(_, cmd = Cmd.FCmd(Future(boom()), (_: Int) => Cmd.NoCmd, None))),
    "a throwing view"        -> (bannerOf(_, onView = () => boom())),
    "an app error with its cause" -> (bannerOf(
      _,
      cmd = Cmd.TermFlowErrorCmd(
        TermFlowError.Unexpected("kaboom", Some(scala.util.Try(boom()).failed.get))
      )
    ))
  ).foreach { (name, run) =>
    test(s"$name is logged once with its stack trace"):
      val logPath = newLogPath()
      assert(SimpleANSIRenderer.formatErrorBanner(run(logPath)) == "Error: kaboom")
      val log = Files.readString(logPath)
      assert(logEntries(log) == 1)
      assert(log.contains("java.lang.IllegalStateException: kaboom"))
      assert(log.linesIterator.exists(line => line.startsWith("\tat ") && line.contains("TuiRuntimeSpec")))
  }

  test("an error without a cause is not logged"):
    val logPath = newLogPath()
    bannerOf(logPath, cmd = Cmd.TermFlowErrorCmd(TermFlowError.Validation("secret"))): Unit
    assert(!Files.exists(logPath))

  test("an unwritable log neither stops the app nor hides the banner"):
    val notADirectory = Files.createTempFile("termflow-errors", ".txt")
    val err           = bannerOf(notADirectory.resolve("termflow.log"), cmd = Cmd.GCmd(()), onUpdate = () => boom())
    assert(SimpleANSIRenderer.formatErrorBanner(err) == "Error: kaboom")

  test("a view failure repeated on consecutive frames is logged once"):
    val logPath = newLogPath()
    val ctxRef  = new AtomicReference[RuntimeCtx[Unit]]()
    val banners = new java.util.concurrent.atomic.AtomicInteger(0)

    // Every frame publishes one message, so each model value is drawn exactly once.
    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        ctxRef.set(ctx)
        Tui(0)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        Tui(model + 1, if model == 5 then Cmd.Exit else Cmd.NoCmd)
      override def view(model: Int): RootNode =
        if model == 5 then throw new IllegalArgumentException("other")
        else if model != 3 then throw new IllegalStateException(s"frame $model")
        else RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val renderer = new TuiRenderer:
      override def render(
        textNode: RootNode,
        err: Option[TermFlowError],
        terminal: TerminalBackend,
        renderMetrics: RenderMetrics
      ): Unit =
        if err.nonEmpty then banners.incrementAndGet(): Unit
        ctxRef.get().publish(Cmd.GCmd(()))

    runLoggingTo(logPath, App, renderer)

    assert(banners.get() == 5)
    val log = Files.readString(logPath)
    assert(logEntries(log) == 3)
    assert(log.contains("frame 0"))
    assert(log.contains("frame 4"), "the same failure is logged again after a frame that worked")
    assert(log.contains("other"), "a different failure is logged")

  test("a Sub raising an exception on its own thread does not kill the runtime"):
    val subFailed = new java.util.concurrent.CountDownLatch(1)
    val backend   = new TrackingTerminalBackend

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        // A subscription whose background thread throws. The runtime runs the
        // loop on a different thread, so the failure must stay contained. The
        // failing thread publishes a follow-up command in a `finally` (so it
        // runs even as the exception propagates) which drives a clean Exit,
        // proving the bus and loop survived the Sub blowing up.
        ctx.registerSub(new Sub[Unit]:
          override def isActive: Boolean = true
          override def cancel(): Unit    = ()
          override def start(): Unit =
            // Explicit Runnable (not a lambda): the body is `Nothing`-typed
            // because it ends in a throw, which a SAM lambda cannot convert to
            // void. The finally still runs as the exception propagates.
            val t = new Thread(
              new Runnable:
                override def run(): Unit =
                  try throw new RuntimeException("sub boom")
                  finally
                    subFailed.countDown()
                    ctx.publish(Cmd.GCmd(()))
            )
            // Swallow the (deliberately) uncaught exception so it does not
            // spam stderr; the latch above already proves the throw happened.
            t.setUncaughtExceptionHandler(
              new Thread.UncaughtExceptionHandler:
                override def uncaughtException(thread: Thread, ex: Throwable): Unit = ()
            )
            t.setDaemon(true)
            t.start()
        )
        Tui(0, Cmd.NoCmd)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        Tui(model, Cmd.Exit)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    Console.withOut(new PrintStream(new ByteArrayOutputStream())):
      TuiRuntime.run(app = App, renderer = new NoopRenderer, terminalBackend = backend, config = TestConfig)

    assert(
      subFailed.await(2, java.util.concurrent.TimeUnit.SECONDS),
      "the Sub thread should have thrown its exception"
    )
    assert(backend.closed.get(), "runtime should shut down cleanly after a Sub failure")

  test("runtime shuts down cleanly with commands still pending in the bus"):
    val cancelled  = new AtomicBoolean(false)
    val updates    = new java.util.concurrent.atomic.AtomicInteger(0)
    val backend    = new TrackingTerminalBackend
    val FirstBurst = 25

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        ctx.registerSub(new Sub[Unit]:
          override def isActive: Boolean = true
          override def cancel(): Unit    = cancelled.set(true)
        )
        // Enqueue a burst, then Exit, then a second burst. Exit is consumed
        // before the trailing commands, so the runtime must tear down with
        // work still queued — cancelling subs and restoring the terminal
        // rather than draining the remainder or hanging.
        (1 to FirstBurst).foreach(_ => ctx.publish(Cmd.GCmd(())))
        ctx.publish(Cmd.Exit)
        (1 to FirstBurst).foreach(_ => ctx.publish(Cmd.GCmd(())))
        Tui(0, Cmd.NoCmd)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        updates.incrementAndGet(): Unit
        Tui(model, Cmd.NoCmd)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    Console.withOut(new PrintStream(new ByteArrayOutputStream())):
      TuiRuntime.run(app = App, renderer = new NoopRenderer, terminalBackend = backend, config = TestConfig)

    assert(updates.get() == FirstBurst, s"only the pre-Exit burst should run; saw ${updates.get()}")
    assert(cancelled.get(), "subscriptions should be cancelled on shutdown")
    assert(backend.closed.get(), "terminal backend should be closed on shutdown")
    val printed = backend.out.toString
    assert(
      printed.contains(ANSI.showCursor) && printed.contains(ANSI.enableAutoWrap) && printed.contains(
        ANSI.exitAltBuffer
      ),
      "terminal state should be restored on shutdown"
    )

  test("a command burst exceeding the per-frame coalescing cap is fully processed without loss"):
    // MaxCoalescedCommandsPerFrame is 4096; exceed it so the drain loop hits
    // its cap in one frame and spills the remainder into a later frame. Every
    // command must still be handled — backpressure buffers, it does not drop.
    val Burst   = 5000
    val handled = new java.util.concurrent.atomic.AtomicInteger(0)
    val frames  = new java.util.concurrent.atomic.AtomicInteger(0)

    val renderer = new TuiRenderer:
      override def render(
        textNode: RootNode,
        err: Option[TermFlowError],
        terminal: TerminalBackend,
        renderMetrics: RenderMetrics
      ): Unit = frames.incrementAndGet(): Unit

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        (1 to Burst).foreach(_ => ctx.publish(Cmd.GCmd(())))
        Tui(0, Cmd.NoCmd)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        val n = handled.incrementAndGet()
        // The final command tears the loop down.
        if n >= Burst then Tui(model, Cmd.Exit) else Tui(model, Cmd.NoCmd)
      override def view(model: Int): RootNode             = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    Console.withOut(new PrintStream(new ByteArrayOutputStream())):
      TuiRuntime.run(app = App, renderer = renderer, terminalBackend = new TestTerminalBackend, config = TestConfig)

    assert(handled.get() == Burst, s"every burst command must be handled; saw ${handled.get()}")
    assert(frames.get() >= 1, "the burst should coalesce into at least one rendered frame")
    assert(frames.get() < Burst, s"thousands of commands must coalesce into few frames; saw ${frames.get()}")

  /** Queues `messages` before the loop starts and returns how many were handled at each frame. */
  private def framesDuringBacklog(messages: Int, updateMillis: Long): List[Int] =
    val drawnAt = new AtomicReference[List[Int]](Nil)

    object App extends TuiApp[Int, Unit]:
      override def init(ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        (1 to messages).foreach(_ => ctx.publish(Cmd.GCmd(())))
        Tui(0)
      override def update(model: Int, msg: Unit, ctx: RuntimeCtx[Unit]): Tui[Int, Unit] =
        if updateMillis > 0 then Thread.sleep(updateMillis)
        Tui(model + 1)
      override def view(model: Int): RootNode =
        drawnAt.updateAndGet(_ :+ model): Unit
        RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[Unit] = Right(())

    val renderer = new TuiRenderer:
      override def render(
        textNode: RootNode,
        err: Option[TermFlowError],
        terminal: TerminalBackend,
        renderMetrics: RenderMetrics
      ): Unit = if drawnAt.get().last == messages then throw new InterruptedException("all handled")

    intercept[InterruptedException]:
      TuiRuntime.run(app = App, renderer = renderer, terminalBackend = new TestTerminalBackend, config = TestConfig)
    drawnAt.get()

  test("a slow update still draws while messages are waiting"):
    // At least 1 s of work. A slower machine only draws more often.
    val drawnAt = framesDuringBacklog(messages = 200, updateMillis = 5)
    assert(drawnAt.size >= 3, s"messages handled at each frame: $drawnAt")

  test("a burst of fast messages shares frames"):
    // Normally one frame. A busy machine can stall for longer than the drain limit, which adds a frame.
    val drawnAt = framesDuringBacklog(messages = 100, updateMillis = 0)
    assert(drawnAt.size < 10, s"messages handled at each frame: $drawnAt")

  /** Publishes "key" while a slow update handles tick 20, and returns how many ticks were handled before it. */
  private def ticksAheadOfKey(run: TuiApp[Int, String] => Unit): Int =
    val ahead = new java.util.concurrent.atomic.AtomicInteger(-1)

    object App extends TuiApp[Int, String]:
      override def init(ctx: RuntimeCtx[String]): Tui[Int, String] =
        Sub.Every(1, () => "tick", ctx): Unit
        Tui(0)
      override def update(ticks: Int, msg: String, ctx: RuntimeCtx[String]): Tui[Int, String] =
        if msg == "key" then
          ahead.set(ticks - 20)
          Tui(ticks, Cmd.Exit)
        else
          Thread.sleep(5)
          if ticks + 1 == 20 then ctx.publish(Cmd.GCmd("key"))
          Tui(ticks + 1)
      override def view(ticks: Int): RootNode               = RootNode(80, 24, children = List.empty, input = None)
      override def toMsg(input: PromptLine): Result[String] = Right("key")

    run(App)
    ahead.get()

  test("a key press waits behind at most one tick of a timer that update cannot keep up with"):
    val ahead = ticksAheadOfKey(app => TuiRuntime.run(app, new NoopRenderer, new TestTerminalBackend, TestConfig))
    assert(ahead == 0 || ahead == 1)

  test("a key press waits behind at most one tick in an app wrapped by Devtools"):
    val ahead = ticksAheadOfKey: app =>
      TuiRuntime.run(
        Devtools.wrap(app, toInputMsg = _ => "key"),
        new NoopRenderer,
        new TestTerminalBackend,
        TestConfig
      )
    assert(ahead == 0 || ahead == 1)

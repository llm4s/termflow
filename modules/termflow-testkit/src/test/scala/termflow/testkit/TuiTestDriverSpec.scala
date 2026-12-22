package termflow.testkit

import org.scalatest.funsuite.AnyFunSuite
import termflow.tui.*
import termflow.tui.TuiPrelude.*

import scala.concurrent.Future
import scala.concurrent.Promise

class TuiTestDriverSpec extends AnyFunSuite:

  // A minimal app whose message ADT exercises every Cmd variant the driver
  // has to handle. `Model` is a plain Int to keep assertions obvious.
  private object TinyApp extends TuiApp[Int, TinyApp.Msg]:
    enum Msg:
      case Inc
      case Plus(delta: Int)
      case Chain(a: Msg, b: Msg)
      case AppendDigit(digit: Int)
      case PublishThenReturn(published: Msg, returned: Msg)
      case PublishExitThenReturn(returned: Msg)
      case Async(value: Int)
      case AsyncUnresolved
      case ReportError(text: String)
      case Bell
      case Notify(title: String, body: String)
      case Quit
      case Noop

    override def init(ctx: RuntimeCtx[Msg]): Tui[Int, Msg] = Tui(0)

    override def update(model: Int, msg: Msg, ctx: RuntimeCtx[Msg]): Tui[Int, Msg] =
      msg match
        case Msg.Inc         => Tui(model + 1)
        case Msg.Plus(d)     => Tui(model + d)
        case Msg.Chain(a, _) => Tui(model, Cmd.GCmd(a))
        case Msg.AppendDigit(digit) =>
          Tui(model * 10 + digit)
        case Msg.PublishThenReturn(published, returned) =>
          ctx.publish(Cmd.GCmd(published))
          Tui(model, Cmd.GCmd(returned))
        case Msg.PublishExitThenReturn(returned) =>
          ctx.publish(Cmd.Exit)
          Tui(model, Cmd.GCmd(returned))
        case Msg.Async(v) =>
          Tui(
            model,
            Cmd.FCmd[Int, Msg](
              task = Future.successful(v),
              toCmd = r => Cmd.GCmd(Msg.Plus(r)),
              onEnqueue = None
            )
          )
        case Msg.AsyncUnresolved =>
          val p = Promise[Int]()
          Tui(
            model,
            Cmd.FCmd[Int, Msg](
              task = p.future,
              toCmd = r => Cmd.GCmd(Msg.Plus(r)),
              onEnqueue = None
            )
          )
        case Msg.ReportError(text) =>
          Tui(model, Cmd.TermFlowErrorCmd(TermFlowError.Validation(text)))
        case Msg.Bell                => Tui(model, Cmd.RequestAttention)
        case Msg.Notify(title, body) => Tui(model, Cmd.Notify(title, body))
        case Msg.Quit                => Tui(model, Cmd.Exit)
        case Msg.Noop                => Tui(model, Cmd.NoCmd)

    override def view(model: Int): RootNode =
      RootNode(
        width = 10,
        height = 1,
        children = List(
          TextNode(XCoord(1), YCoord(1), List(Text(s"n=$model", Style())))
        ),
        input = None
      )

    override def toMsg(input: PromptLine): Result[Msg] = Right(Msg.Noop)

  private def driver(): TuiTestDriver[Int, TinyApp.Msg] =
    val d = TuiTestDriver(TinyApp, width = 10, height = 1)
    d.init()
    d

  test("init captures the initial model and renders a frame"):
    val d = driver()
    assert(d.model == 0)
    assert(!d.exited)
    val text = GoldenFrame.serialize(d.frame)
    assert(text.contains("|n=0       |"))

  test("model accessor throws before init"):
    val d  = TuiTestDriver(TinyApp, width = 10, height = 1)
    val ex = intercept[IllegalStateException](d.model)
    assert(ex.getMessage.contains("before init()"))

  test("init called twice throws"):
    val d  = driver()
    val ex = intercept[IllegalStateException](d.init())
    assert(ex.getMessage.contains("called twice"))

  test("send applies a pure update and updates the frame"):
    val d = driver()
    d.send(TinyApp.Msg.Inc)
    assert(d.model == 1)
    val text = GoldenFrame.serialize(d.frame)
    assert(text.contains("|n=1       |"))

  test("Cmd.Exit sets the exited flag and blocks further sends"):
    val d = driver()
    d.send(TinyApp.Msg.Quit)
    assert(d.exited)
    val ex = intercept[IllegalStateException](d.send(TinyApp.Msg.Inc))
    assert(ex.getMessage.contains("after Cmd.Exit"))

  test("Cmd.GCmd is dispatched as a follow-up message"):
    val d = driver()
    d.send(TinyApp.Msg.Chain(TinyApp.Msg.Plus(3), TinyApp.Msg.Noop))
    assert(d.model == 3)

  test("commands published during update are processed before the returned Cmd"):
    val d = driver()
    d.send(TinyApp.Msg.PublishThenReturn(TinyApp.Msg.AppendDigit(1), TinyApp.Msg.AppendDigit(2)))
    assert(d.model == 12)

  test("Cmd.Exit stops processing queued follow-up commands"):
    val d = driver()
    d.send(TinyApp.Msg.PublishExitThenReturn(TinyApp.Msg.AppendDigit(2)))
    assert(d.exited)
    assert(d.model == 0)

  test("Cmd.FCmd with Future.successful resolves eagerly"):
    val d = driver()
    d.send(TinyApp.Msg.Async(5))
    assert(d.model == 5)

  test("Cmd.FCmd with an unresolved Future throws with guidance"):
    val d  = driver()
    val ex = intercept[IllegalStateException](d.send(TinyApp.Msg.AsyncUnresolved))
    assert(ex.getMessage.contains("non-completed Future"))
    assert(ex.getMessage.contains("Future.successful"))

  test("Cmd.TermFlowErrorCmd is captured without exiting"):
    val d = driver()
    d.send(TinyApp.Msg.ReportError("nope"))
    assert(!d.exited)
    assert(d.observedErrors == List(TermFlowError.Validation("nope")))

  test("Cmd.NoCmd is a no-op"):
    val d = driver()
    d.send(TinyApp.Msg.Noop)
    assert(d.model == 0)

  test("Cmd.RequestAttention is recorded by attentionCount"):
    val d = driver()
    d.send(TinyApp.Msg.Bell)
    d.send(TinyApp.Msg.Bell)
    assert(d.attentionCount == 2)
    assert(!d.exited)

  test("Cmd.Notify is recorded as (title, body) in order"):
    val d = driver()
    d.send(TinyApp.Msg.Notify("Build", "done"))
    d.send(TinyApp.Msg.Notify("Tests", "green"))
    assert(d.observedNotifications == List(("Build", "done"), ("Tests", "green")))

  test("cmds records every applied Cmd in order"):
    val d = driver()
    d.send(TinyApp.Msg.Inc)  // produces Cmd.NoCmd (default Tui cmd)
    d.send(TinyApp.Msg.Quit) // produces Cmd.Exit
    // The init call produced a Cmd.NoCmd as well, so the sequence is
    // NoCmd (init), NoCmd (Inc), Exit (Quit).
    assert(d.cmds == List(Cmd.NoCmd, Cmd.NoCmd, Cmd.Exit))

  // --- advanceTime ----------------------------------------------------------

  /** Model is a log of (message, virtual time seen in `update`). */
  private class TimerApp(
    onInit: RuntimeCtx[String] => Unit,
    onMsg: (String, RuntimeCtx[String]) => Cmd[String] = (_, _) => Cmd.NoCmd
  ) extends TuiApp[Vector[(String, Long)], String]:
    override def init(ctx: RuntimeCtx[String]): Tui[Vector[(String, Long)], String] =
      onInit(ctx)
      Tui(Vector.empty)
    override def update(
      m: Vector[(String, Long)],
      msg: String,
      ctx: RuntimeCtx[String]
    ): Tui[Vector[(String, Long)], String] =
      Tui(m :+ (msg -> ctx.clock.instant().toEpochMilli), onMsg(msg, ctx))
    override def view(m: Vector[(String, Long)]): RootNode = RootNode(10, 1, Nil, None)
    override def toMsg(input: PromptLine): Result[String]  = Right(input.value)

  private def timerDriver(app: TimerApp): TuiTestDriver[Vector[(String, Long)], String] =
    val d = TuiTestDriver(app, width = 10, height = 1)
    d.init()
    d

  private def now(d: TuiTestDriver[?, ?]): Long = d.ctx.manualClock.currentMillis

  test("advanceTime: update sees each tick's own time"):
    val d = timerDriver(TimerApp(ctx => Sub.Every(100L, () => "t", ctx): Unit))
    d.advanceTime(250L)
    assert(d.model == Vector("t" -> 100L, "t" -> 200L))
    assert(now(d) == 250L)
    d.advanceTime(50L)
    assert(d.model.last == ("t" -> 300L))

  test("advanceTime: a timer that cancels itself on its first tick ticks once"):
    var timer: Sub[String] = Sub.NoSub
    val d = timerDriver(
      TimerApp(
        ctx => timer = Sub.Every(100L, () => "t", ctx),
        (_, _) => { timer.cancel(); Cmd.NoCmd }
      )
    )
    d.advanceTime(500L)
    assert(d.model == Vector("t" -> 100L))
    assert(now(d) == 500L)

  test("advanceTime: a timer replaced by a slower one follows the new period"):
    var timer: Sub[String] = Sub.NoSub
    val d = timerDriver(
      TimerApp(
        ctx => timer = Sub.Every(100L, () => "fast", ctx),
        (msg, ctx) =>
          if msg == "fast" then
            timer.cancel()
            timer = Sub.Every(200L, () => "slow", ctx)
          Cmd.NoCmd
      )
    )
    d.advanceTime(500L)
    assert(d.model == Vector("fast" -> 100L, "slow" -> 300L, "slow" -> 500L))

  test("advanceTime: two timers interleave, and ties follow registration order"):
    val d = timerDriver(TimerApp { ctx =>
      Sub.Every(100L, () => "a", ctx): Unit
      Sub.Every(150L, () => "b", ctx): Unit
    })
    d.advanceTime(300L)
    assert(d.model == Vector("a" -> 100L, "b" -> 150L, "a" -> 200L, "a" -> 300L, "b" -> 300L))

  test("advanceTime: a timer started by a tick's follow-up command fires in the remaining time"):
    val d = timerDriver(
      TimerApp(
        ctx => Sub.Every(200L, () => "a", ctx): Unit,
        (msg, ctx) =>
          msg match
            case "a"     => Cmd.GCmd("start")
            case "start" => Sub.Every(50L, () => "b", ctx): Unit; Cmd.NoCmd
            case _       => Cmd.NoCmd
      )
    )
    d.advanceTime(320L)
    assert(d.model == Vector("a" -> 200L, "start" -> 200L, "b" -> 250L, "b" -> 300L))
    assert(now(d) == 320L)

  test("advanceTime: stops at the tick that exits the app"):
    val d = timerDriver(TimerApp(ctx => Sub.Every(100L, () => "t", ctx): Unit, (_, _) => Cmd.Exit))
    d.advanceTime(500L)
    assert(d.exited)
    assert(d.model == Vector("t" -> 100L))
    assert(now(d) == 100L)

  test("advanceTime: zero duration fires no tick but applies published commands"):
    val d = timerDriver(TimerApp(ctx => Sub.Every(100L, () => "t", ctx): Unit))
    d.ctx.publish(Cmd.GCmd("published"))
    d.advanceTime(0L)
    assert(d.model == Vector("published" -> 0L))
    assert(now(d) == 0L)
    d.advanceTime(100L)
    assert(d.model.last == ("t" -> 100L))

  test("advanceTime: a negative duration is rejected"):
    val d = timerDriver(TimerApp(_ => ()))
    assertThrows[IllegalArgumentException](d.advanceTime(-1L))

# Stream output into a scrollback view

`LogView` is a stateless renderer that takes a `Seq[String]` and a
`scrollOffset`, counted in display rows up from the newest one: `0`
shows the tail, `maxScroll` the oldest text. The app owns the buffer
and decides whether to auto-tail (stay pinned to the latest line) or
pause (when the user has scrolled up).

This pattern fits any streaming source: LLM tokens, build output,
log tails, network frames.

## Pattern

1. Hold the buffer (`Vector[String]`) plus a `scrollOffset` on the
   model. Offset `0` means auto-tail.
2. As new lines arrive (via `Cmd.GCmd(NewLine(...))` or
   `Sub.Every` polling), append to the buffer. At offset `0` the view
   follows by itself; otherwise add the new rows to `scrollOffset`, so
   the text on screen stays put.
3. ArrowUp adds to `scrollOffset`, ArrowDown subtracts from it.

## Code

```scala
import termflow.tui.widgets

final case class Model(
  buffer:       Vector[String],
  scrollOffset: Int              // display rows up from the newest
):
  def autoTail: Boolean = scrollOffset == 0

  def scrollTo(offset: Int, viewW: Int, viewH: Int): Model =
    val maxScr = widgets.LogView.maxScroll(buffer, viewW, viewH, wrap = true)
    copy(scrollOffset = math.max(0, math.min(maxScr, offset)))

  def append(line: String, viewW: Int, viewH: Int): Model =
    val next = copy(buffer = (buffer :+ line).takeRight(2000))   // bound the history
    if autoTail then next
    else
      val added = widgets.LogView.displayLineCount(Seq(line), viewW, wrap = true)
      next.scrollTo(scrollOffset + added, viewW, viewH)

enum Msg:
  case TokenArrived(text: String)
  case Up
  case Down

def update(m: Model, msg: Msg, ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
  val viewW = ctx.terminal.width - 4
  val viewH = 16
  msg match
    case Msg.TokenArrived(t) => m.append(t, viewW, viewH).tui
    case Msg.Up              => m.scrollTo(m.scrollOffset + 1, viewW, viewH).tui
    case Msg.Down            => m.scrollTo(m.scrollOffset - 1, viewW, viewH).tui

def view(m: Model): RootNode =
  given Theme = Theme.dark
  val viewW = 80 - 4
  val nodes = widgets.LogView(
    lines        = m.buffer,
    width        = viewW,
    height       = 16,
    scrollOffset = m.scrollOffset,
    at           = Coord(2.x, 2.y),
    wrap         = true
  )
  RootNode(80, 24, children = nodes, input = None)
```

## Notes

- **Bound the buffer.** `takeRight(2000)` keeps the history finite —
  important when streams can run for hours. The actual cap depends on
  your domain.
- **Token vs line.** If your source emits tokens (LLM-style), keep a
  *partial-line* string on the side and only append to `buffer` when
  you see a `\n`. Otherwise every token becomes its own row.
- **Auto-tail toggles automatically.** When the user scrolls back to
  the bottom, the offset is `0` and `autoTail` is true again — the
  convention every chat client uses.
- **Dropping `wrap = true`** truncates rather than wrapping; the
  `maxScroll` math still works either way.
- **Mouse-wheel scrollback.** Wire mouse events through
  `LogView.scrollDelta(event, viewport, ticksPerDetent)` — it returns
  `Some(delta)` only when the scroll lands inside the viewport rectangle
  you describe with `LogView.Viewport(at, width, height)`. Reuse the
  same `at` / `width` / `height` you passed to `LogView.apply`, and
  subtract the returned delta from `scrollOffset`: it is negative for a
  wheel turned up, towards older text.
  Outside-the-viewport events return `None` so a wheel hovering over the
  prompt or the status row won't accidentally page through history.
  Default `ticksPerDetent = 3` matches the speed terminal users expect;
  pass `1` for one-line-per-detent. Keyboard equivalents (↑/↓, PageUp /
  PageDown, End) keep working when mouse reporting is unavailable —
  always wire both.

For an end-to-end example, see
[`apps.echo.EchoApp`](https://github.com/llm4s/termflow/blob/main/modules/termflow-sample/src/main/scala/termflow/apps/echo/EchoApp.scala),
which uses a hand-rolled line column instead of `LogView` but
implements the same scrollback semantics — you can swap to `LogView`
in 20 lines.

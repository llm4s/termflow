package termflow.tui

import termflow.tui.Tui.tui

import java.util.concurrent.atomic.AtomicInteger
import scala.collection.mutable
import scala.util.control.NonFatal

/**
 * In-memory recording primitives for time-travel debugging of TermFlow apps.
 *
 * The [[TuiApp]] contract is already pure with respect to `model` and `msg`,
 * which is exactly the property Elm's debugger exploits. This object provides
 * the data structures an app (or a future devtools wrapper) needs to capture
 * a sequence of `(msg, model)` transitions and inspect or rewind them.
 *
 * ## Phase 1 (this object)
 *
 *   - [[Devtools.History]] — bounded immutable ring buffer of [[Devtools.Frame]]s
 *   - [[Devtools.Frame]] — one transition: timestamp, optional `Msg`, resulting `Model`
 *   - Apps record manually in `update`; nothing in the runtime changes
 *
 * ## Phase 2 — Panel viewer + app decorator
 *
 * [[Devtools.Panel]] is a read-only viewer: takes a `History` plus a
 * cursor index and renders a scrollable list of recent frames. Apps
 * integrate by holding a cursor `Int` in their model and forwarding
 * arrow keys / Enter to `Panel.handleKey`. Enter returns the selected
 * frame's index so the app can rewind via [[Devtools.History.rewindTo]].
 *
 * [[Devtools.wrap]] takes any [[TuiApp]] and returns a wrapped `TuiApp`
 * that records every inner transition automatically, toggles between
 * Live and Inspect modes on a hotkey, and rewinds to the selected frame
 * on Enter. Relies on the deferred-start contract from PR #95 / #110:
 * the inner app's `Sub.*` registrations are captured but not started,
 * and the wrapper runs its own `Sub.InputKey` against the real
 * terminal. See [[Devtools.wrap]]'s ScalaDoc for the integration call.
 *
 * ## Manual integration today
 *
 * {{{
 * case class Model(
 *   count: Int,
 *   history: Devtools.History[Msg, Model]
 * )
 *
 * def init(ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
 *   val initial = Model(0, Devtools.History.empty(capacity = 200))
 *   initial.copy(history = initial.history.snapshot(initial)).tui
 *
 * def update(m: Model, msg: Msg, ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
 *   val nextModel = msg match
 *     case Msg.Inc => m.copy(count = m.count + 1)
 *     case Msg.Dec => m.copy(count = m.count - 1)
 *   nextModel.copy(history = nextModel.history.record(msg, nextModel)).tui
 *
 * // Later, dump the recording to a file or surface it in a debug overlay:
 * println(model.history.toReport)
 * }}}
 */
object Devtools:

  /** Most messages from `ctx.publish` that [[wrap]] keeps during one pause. */
  private val MaxPublishedWhilePaused = 1000

  /** Wall-clock timestamp from `System.currentTimeMillis`. */
  def now(): Long = System.currentTimeMillis()

  /**
   * One entry in a [[History]] — a snapshot of the model after a transition,
   * with the message that caused it.
   *
   * @param index           Monotonically increasing position in the recording. Survives ring-buffer wrap-around.
   * @param timestampMillis Wall-clock time the frame was captured.
   * @param msg             The dispatched message, or `None` for an initial `snapshot`.
   * @param model           The model after the transition (or the initial state).
   */
  final case class Frame[+Msg, +Model](
    index: Int,
    timestampMillis: Long,
    msg: Option[Msg],
    model: Model
  )

  /**
   * Bounded immutable ring buffer of [[Frame]]s.
   *
   * `capacity` is the maximum number of frames retained; once full, recording
   * a new frame discards the oldest. The `index` on each frame is unique
   * across the lifetime of the history (it does **not** reset on wrap), so
   * callers can refer to a specific frame even after older entries have
   * been evicted — `at(index)` returns `None` once a frame has fallen off
   * the back.
   *
   * Every transition method returns a new `History` — the receiver is never
   * mutated.
   *
   * @param capacity  Maximum number of retained frames. Must be positive.
   * @param frames    Frames in chronological order, oldest first.
   * @param nextIndex The index that will be assigned to the next recorded frame.
   */
  final case class History[+Msg, +Model] private[tui] (
    capacity: Int,
    frames: Vector[Frame[Msg, Model]],
    nextIndex: Int
  ):
    require(capacity > 0, s"History capacity must be > 0 (got $capacity)")

    /** Number of frames currently retained. */
    def size: Int = frames.size

    /** `true` when no frames have been recorded yet. */
    def isEmpty: Boolean = frames.isEmpty

    /** `true` when the buffer is at capacity; the next record will evict the oldest. */
    def isFull: Boolean = frames.size == capacity

    /** Most recent frame, if any. */
    def latest: Option[Frame[Msg, Model]] = frames.lastOption

    /** Oldest retained frame, if any. */
    def oldest: Option[Frame[Msg, Model]] = frames.headOption

    /** Look up a frame by its (lifetime-unique) index. Returns `None` if evicted. */
    def at(index: Int): Option[Frame[Msg, Model]] =
      frames.find(_.index == index)

    /**
     * Record an initial-state snapshot (no causing message).
     *
     * Conventionally used once after `init` to capture the starting model.
     * Multiple snapshots are allowed if the app wants to mark waypoints,
     * but the more idiomatic way to log them is `record(msg, model)`.
     */
    def snapshot[M2 >: Model](model: M2, atMillis: Long = now()): History[Msg, M2] =
      append(Frame(nextIndex, atMillis, None, model))

    /** Record a `(msg → model)` transition. */
    def record[Ms2 >: Msg, M2 >: Model](
      msg: Ms2,
      model: M2,
      atMillis: Long = now()
    ): History[Ms2, M2] =
      append(Frame(nextIndex, atMillis, Some(msg), model))

    private def append[Ms2 >: Msg, M2 >: Model](f: Frame[Ms2, M2]): History[Ms2, M2] =
      val nextFrames = if isFull then frames.tail :+ f else frames :+ f
      copy(frames = nextFrames, nextIndex = nextIndex + 1)

    /**
     * Truncate history at the given frame index, preserving frames up to and
     * including `index` and dropping everything after.
     *
     * After a successful rewind, `nextIndex` is set to `index + 1` so that
     * subsequently recorded frames continue with fresh, monotonically
     * increasing indices. Returns `None` if the requested index isn't in the
     * retained window (either never recorded or already evicted).
     */
    def rewindTo(index: Int): Option[History[Msg, Model]] =
      val keepUpto = frames.indexWhere(_.index == index)
      if keepUpto < 0 then None
      else Some(copy(frames = frames.take(keepUpto + 1), nextIndex = index + 1))

    /**
     * Drop every retained frame but keep `capacity` and `nextIndex`.
     *
     * Useful between independent scenarios in long-lived sessions; the
     * preserved `nextIndex` means later frames don't collide with previously
     * exported references.
     */
    def cleared: History[Msg, Model] = copy(frames = Vector.empty)

    /**
     * Render a human-readable text dump of the recording.
     *
     * Format is one line per frame:
     * {{{
     *   #  4 | t=+ 120ms | Increment       | Model(count=3)
     * }}}
     * Timestamps are reported relative to the first retained frame for
     * readability. Useful for printing on shutdown, logging, or pasting
     * into a bug report.
     */
    def toReport: String =
      if frames.isEmpty then "(no recorded frames)"
      else
        val base = frames.head.timestampMillis
        val sb   = new StringBuilder
        sb.append(s"History — ${frames.size}/$capacity frames retained\n")
        frames.foreach { f =>
          val rel = f.timestampMillis - base
          val msg = f.msg.fold("(initial)")(_.toString)
          sb.append(
            f"  #${f.index}%4d | t=+${rel}%5dms | ${WCWidth.fitToCells(truncate(msg, 32), 32)} | ${truncate(f.model.toString, 60)}\n"
          )
        }
        sb.toString

    private def truncate(s: String, maxCells: Int): String =
      if WCWidth.stringWidth(s) <= maxCells then s
      else WCWidth.clipToCells(s, maxCells - 1) + "…"

  object History:

    /** Build an empty history with the given retention capacity. */
    def empty[Msg, Model](capacity: Int): History[Msg, Model] =
      History(capacity, Vector.empty, 0)

  /**
   * Widget for viewing and navigating a [[Devtools.History]].
   *
   * Panel is a thin read-only projection over a History: the caller
   * holds a cursor index in their model, forwards navigation keys
   * via [[Panel.handleKey]], and renders the panel via [[Panel.view]].
   * On `Enter`, `handleKey` returns the selected frame's
   * lifetime-unique index so the app can call
   * [[Devtools.History.rewindTo]] to time-travel.
   *
   * ## Integration pattern
   *
   * {{{
   * case class Model(
   *   count: Int,
   *   history: Devtools.History[Msg, Model],
   *   devCursor: Int,
   *   devFocused: Boolean
   * )
   *
   * // In update:
   * case Msg.Inc =>
   *   val next = model.copy(count = model.count + 1)
   *   next.copy(history = next.history.record(msg, next)).tui
   *
   * case Msg.DevKey(k) =>
   *   val (cursor, maybeIdx) = Devtools.Panel.handleKey(model.devCursor, model.history, k)
   *   maybeIdx match
   *     case None      => model.copy(devCursor = cursor).tui
   *     case Some(idx) =>
   *       // Rewind: restore the selected frame's model. Use the Option API
   *       // rather than `.get` — the frame can be evicted from the ring
   *       // buffer between the keypress and a later rewind across ticks.
   *       (model.history.at(idx), model.history.rewindTo(idx)) match
   *         case (Some(frame), Some(rewound)) =>
   *           frame.model.copy(history = rewound, devCursor = cursor).tui
   *         case _ =>
   *           model.copy(devCursor = cursor).tui
   *
   * // In view:
   * Devtools.Panel.view(
   *   history  = model.history,
   *   cursor   = model.devCursor,
   *   width    = 60,
   *   visibleRows = 10,
   *   focused  = model.devFocused
   * )
   * }}}
   *
   * The Panel itself doesn't own state — the caller parks the cursor
   * `Int` wherever makes sense (directly in the model, inside a wrapper
   * struct, etc). Stateless rendering keeps composition simple.
   *
   * ## Row format
   *
   * Each frame is rendered as:
   * {{{
   * #  4 · +120ms · Msg.Inc
   * }}}
   *
   * The model snapshot is deliberately elided (models can be large);
   * callers who want full details can print `history.toReport` on
   * the side or use `history.at(cursor)` to drill in.
   */
  object Panel:

    /**
     * Process one keystroke. Returns the next cursor index and, if the
     * key was `Enter` (or `Space`) on a valid frame, the selected
     * frame's lifetime-unique `index` for the caller to rewind to.
     *
     * The cursor is a zero-based position into `history.frames` — not
     * the frame's own `index`. That's so it keeps pointing at a row
     * as frames scroll off the back of the ring buffer.
     *
     * Behaviour:
     *   - `ArrowUp` / `ArrowDown` move the cursor within the retained range
     *   - `Home` / `End`          jump to first / last retained frame
     *   - `Enter` / `Space`       return the selected frame's `Frame.index`
     *   - other keys              no change
     *
     * Empty-history operation is a no-op — cursor stays where it is and
     * Enter returns `None`.
     */
    def handleKey[Msg, Model](
      cursor: Int,
      history: History[Msg, Model],
      key: KeyDecoder.InputKey
    ): (Int, Option[Int]) =
      import KeyDecoder.InputKey.*
      val size = history.size
      if size == 0 then (cursor, None)
      else
        val clamped = math.max(0, math.min(size - 1, cursor))
        key match
          case ArrowUp   => (math.max(0, clamped - 1), None)
          case ArrowDown => (math.min(size - 1, clamped + 1), None)
          case Home      => (0, None)
          case End       => (size - 1, None)
          case Enter | CharKey(' ') =>
            val frame = history.frames(clamped)
            (clamped, Some(frame.index))
          case _ => (clamped, None)

    /**
     * Render the panel as a [[BoxNode]] with a title row, a divider,
     * and `visibleRows` body rows drawn from the tail of `history`.
     *
     * Sizing mirrors [[termflow.tui.widgets.Table]]: total height is
     * `2 + visibleRows` cells (title + divider + viewport). Rows that
     * don't have a frame render as blanks so the panel has a stable
     * height regardless of how full the history is.
     *
     * Focus gates the cursor: only a focused panel shows the `▸ `
     * marker + inverse-video row.
     *
     * @param history     The recording to display.
     * @param cursor      Zero-based index into the visible frames list.
     * @param at          Top-left cell. Defaults to `(1, 1)`.
     * @param width       Total width in cells (minimum 10).
     * @param visibleRows Viewport height in cells.
     * @param focused     Whether the panel currently has focus.
     * @param title       Title-row text.
     */
    def view[Msg, Model](
      history: History[Msg, Model],
      cursor: Int,
      at: Coord = Coord(XCoord(1), YCoord(1)),
      width: Int = 60,
      visibleRows: Int = 10,
      focused: Boolean = false,
      title: String = "Devtools History"
    )(using theme: Theme): VNode =
      val w       = math.max(10, width)
      val rowsH   = math.max(1, visibleRows)
      val frames  = history.frames
      val size    = frames.size
      val clamped = math.max(0, math.min(math.max(0, size - 1), cursor))

      val headerLabel = WCWidth.fitToCells(s"$title (${size}/${history.capacity})", w)
      val headerStyle = Style(fg = theme.primary, bold = true)
      val headerRow   = TextNode(at.x, at.y, List(Text(headerLabel, headerStyle)))
      val divider     = TextNode(at.x, at.y + 1, List(Text("─" * w, Style(fg = theme.primary))))

      // Scroll so the cursor stays in-view (simple window-follow logic).
      val scrollOffset =
        if size <= rowsH then 0
        else if clamped < rowsH then 0
        else math.min(size - rowsH, clamped - rowsH + 1)

      val baseTs = frames.headOption.map(_.timestampMillis).getOrElse(0L)

      val bodyRows = (0 until rowsH).map { r =>
        val idx  = scrollOffset + r
        val rowY = at.y + 2 + r
        if idx >= size then TextNode(at.x, rowY, List(Text(" " * w, Style())))
        else
          val f          = frames(idx)
          val rel        = f.timestampMillis - baseTs
          val msgText    = f.msg.fold("(initial)")(_.toString)
          val line       = f"#${f.index}%4d · +${rel}%5dms · ${msgText}"
          val truncated  = WCWidth.fitToCells(line, w - 2)
          val isSelected = idx == clamped
          val showCursor = isSelected && focused
          val prefix     = if showCursor then "▸ " else "  "
          val style =
            if showCursor then Style(fg = theme.background, bg = theme.primary)
            else Style(fg = theme.foreground)
          TextNode(at.x, rowY, List(Text(prefix, style), Text(truncated, style)))
      }.toList

      BoxNode(
        at.x,
        at.y,
        w,
        2 + rowsH,
        children = headerRow :: divider :: bodyRows,
        style = Style()
      )

    /** Total rendered height in cells (title + divider + viewport). */
    def height(visibleRows: Int): Int = 2 + math.max(1, visibleRows)

    /** Minimum panel width. */
    def width(lineWidth: Int): Int = math.max(10, lineWidth)

  // -------------------------------------------------------------------------
  // Phase 2b — Devtools.wrap app decorator
  // -------------------------------------------------------------------------

  /** Mode flag for a [[wrap]]ped app. */
  enum WrapMode:

    /** Inner app runs normally; keys are forwarded via `toInputMsg`. */
    case Live

    /** Inner app is paused; the Devtools.Panel is rendered as a modal viewer. */
    case Inspect

  /**
   * Outer model for a [[wrap]]ped app. Holds the inner model plus the
   * recording, the current mode, and the Inspect cursor.
   */
  final case class Wrapped[M, +Ms](
    inner: M,
    history: History[Ms, M],
    mode: WrapMode,
    cursor: Int,
    terminalWidth: Int,
    terminalHeight: Int
  )

  /** Outer message ADT for a [[wrap]]ped app. */
  enum WrapMsg[+Ms]:

    /** Toggle Live <-> Inspect. Fired by the configured hotkey. */
    case Toggle

    /** Wrap an inner app message so it flows through the outer update. */
    case Inner[Ms](msg: Ms) extends WrapMsg[Ms]

    /** Raw key event from the wrapper's own `Sub.InputKey`. */
    case Key(k: KeyDecoder.InputKey)

    /** Input-source error forwarded from the wrapper's `Sub.InputKey`. */
    case KeyError(e: Throwable)

  /**
   * Wrap a [[TuiApp]] with devtools. Records every `inner.update`
   * transition into a [[History]], listens for a hotkey to toggle
   * between Live and Inspect modes, and lets the user rewind to any
   * recorded frame by pressing `Enter` in Inspect.
   *
   * {{{
   * object Counter:
   *   enum Msg:
   *     case Inc, Dec, Key(k: KeyDecoder.InputKey)
   *   val App: TuiApp[Int, Msg] = ...
   *
   *   @main def run(): Unit =
   *     TuiRuntime.run(Devtools.wrap(App, toInputMsg = Msg.Key.apply))
   * }}}
   *
   * ## How the wrapper intercepts input
   *
   * The wrapper's `init` calls `inner.init` with a fake [[RuntimeCtx]]:
   *
   *   - `terminal.reader` is an empty `StringReader` so the inner's
   *     `Sub.InputKey` creates a `ConsoleKeyPressSource` that
   *     immediately hits end-of-stream and exits harmlessly.
   *   - `registerSub` splits the inner's subs by kind:
   *     - Any [[Sub.InputSub]] (e.g. the inner's `Sub.InputKey`) is
   *       captured but never started — the wrapper feeds the inner its
   *       own input stream so keystrokes can be intercepted for
   *       time-travel. Relies on the deferred-start contract from
   *       PR #110 so the reader thread stays dormant.
   *     - All other subs (`Sub.Every` timers, `Sub.TerminalResize`
   *       polls, custom event sources) are started immediately, and
   *       an adapter is registered on the real ctx so they're
   *       cancelled when the wrapped app exits. Their ticks flow
   *       through the fake ctx's `publish` and arrive at the wrapper
   *       as `WrapMsg.Inner(...)` — exactly the shape the outer loop
   *       expects.
   *   - `publish` forwards inner commands to the real ctx, lifted to
   *     the outer `WrapMsg[Ms]` type.
   *
   * The wrapper then registers its own `Sub.InputKey` against the
   * real ctx. Keys arrive as `WrapMsg.Key(k)`:
   *
   *   - If `k == toggleKey` → flip mode.
   *   - Else if mode is Live → dispatch `WrapMsg.Inner(toInputMsg(k))`
   *     and let the inner update run normally.
   *   - Else (Inspect) → route to [[Panel.handleKey]]. On Enter, rewind
   *     the inner model from the selected frame and exit Inspect.
   *
   * While in Inspect mode the inner model is frozen so the user can scrub
   * history without it advancing underneath them:
   *
   *   - Messages from inner commands, including `Cmd.FCmd` results, are held
   *     and applied in order when the user returns to Live. After a rewind
   *     they are applied to the selected frame's model, just as a result
   *     that arrives after the rewind would be.
   *   - Messages from `ctx.publish` (custom subs, resize events, the app's
   *     own threads) are held too, but only the first 1000 per pause, so a
   *     busy source cannot fill the memory.
   *   - [[Sub.Every]] ticks are dropped. The timer carries on in Live.
   *
   * Held messages live in the returned app, not in its model, so do not run
   * one wrapped app in two runtimes at once.
   *
   * @param inner       The inner TuiApp to wrap.
   * @param toInputMsg  How to turn a raw `InputKey` into the inner's
   *                    own message ADT. Typically `Msg.Key.apply` or
   *                    similar constructor.
   * @param capacity    Max retained history frames (default 500).
   * @param toggleKey   Which key toggles Live <-> Inspect
   *                    (default `Ctrl+G`, which decodes cleanly
   *                    through `KeyDecoder`).
   * @param devTheme    Theme used for the Inspect-mode UI (independent
   *                    of whatever theme the inner app uses).
   */
  def wrap[M, Ms](
    inner: TuiApp[M, Ms],
    toInputMsg: KeyDecoder.InputKey => Ms,
    capacity: Int = 500,
    toggleKey: KeyDecoder.InputKey = KeyDecoder.InputKey.Ctrl('G'),
    devTheme: Theme = Theme.dark
  ): TuiApp[Wrapped[M, Ms], WrapMsg[Ms]] = new TuiApp[Wrapped[M, Ms], WrapMsg[Ms]]:

    // Inner messages that arrived in Inspect mode. Only used on the runtime loop thread.
    private val held = mutable.ArrayBuffer.empty[Ms]
    // Read by the threads that publish to the inner ctx.
    @volatile private var paused     = false
    private val publishedWhilePaused = new AtomicInteger(0)

    override def init(ctx: RuntimeCtx[WrapMsg[Ms]]): Tui[Wrapped[M, Ms], WrapMsg[Ms]] =
      held.clear()
      paused = false
      val fake    = innerCtx(ctx)
      val initial = inner.init(fake)
      // Wrapper's own input source, running against the REAL ctx.
      Sub.InputKey[WrapMsg[Ms]](WrapMsg.Key.apply, WrapMsg.KeyError.apply, ctx)
      val history = History.empty[Ms, M](capacity).snapshot(initial.model)
      Tui(
        Wrapped(
          inner = initial.model,
          history = history,
          mode = WrapMode.Live,
          cursor = 0,
          terminalWidth = ctx.terminal.width,
          terminalHeight = ctx.terminal.height
        ),
        liftCmd(initial.cmd)
      )

    override def update(
      m: Wrapped[M, Ms],
      msg: WrapMsg[Ms],
      ctx: RuntimeCtx[WrapMsg[Ms]]
    ): Tui[Wrapped[M, Ms], WrapMsg[Ms]] =
      val sized = m.copy(terminalWidth = ctx.terminal.width, terminalHeight = ctx.terminal.height)
      msg match
        case WrapMsg.Toggle =>
          sized.mode match
            case WrapMode.Live =>
              publishedWhilePaused.set(0)
              paused = true
              // Park the cursor on the most recent frame when entering Inspect.
              sized.copy(mode = WrapMode.Inspect, cursor = math.max(0, sized.history.size - 1)).tui
            case WrapMode.Inspect => resume(sized, ctx)

        case WrapMsg.Inner(innerMsg) =>
          if sized.mode == WrapMode.Inspect then
            held += innerMsg
            sized.tui
          else updateInner(sized, innerMsg, ctx)

        case WrapMsg.Key(k) =>
          if k == toggleKey then update(sized, WrapMsg.Toggle, ctx)
          else
            sized.mode match
              case WrapMode.Live =>
                update(sized, WrapMsg.Inner(toInputMsg(k)), ctx)
              case WrapMode.Inspect =>
                val (cursor, maybeIdx) = Panel.handleKey(sized.cursor, sized.history, k)
                maybeIdx match
                  case None => sized.copy(cursor = cursor).tui
                  case Some(idx) =>
                    val frame   = sized.history.at(idx).get
                    val rewound = sized.history.rewindTo(idx).get
                    resume(
                      sized.copy(
                        inner = frame.model,
                        history = rewound,
                        cursor = math.max(0, math.min(rewound.size - 1, cursor))
                      ),
                      ctx
                    )

        case WrapMsg.KeyError(_) =>
          sized.tui

    private def updateInner(
      m: Wrapped[M, Ms],
      msg: Ms,
      ctx: RuntimeCtx[WrapMsg[Ms]]
    ): Tui[Wrapped[M, Ms], WrapMsg[Ms]] =
      val next = inner.update(m.inner, msg, innerCtx(ctx))
      Tui(m.copy(inner = next.model, history = m.history.record(msg, next.model)), liftCmd(next.cmd))

    /** Return to Live and apply the held messages in the order they arrived. */
    private def resume(
      m: Wrapped[M, Ms],
      ctx: RuntimeCtx[WrapMsg[Ms]]
    ): Tui[Wrapped[M, Ms], WrapMsg[Ms]] =
      val messages = held.toList
      held.clear()
      paused = false
      messages
        .foldLeft(m.copy(mode = WrapMode.Live)) { (acc, msg) =>
          // One bad message must not lose the others, so report it here as the runtime would.
          try
            val next = updateInner(acc, msg, ctx)
            ctx.publish(next.cmd)
            next.model
          catch
            case NonFatal(e) =>
              ctx.publish(Cmd.TermFlowErrorCmd(TermFlowError.Unexpected(TuiRuntime.unexpectedMessage(e), Some(e))))
              acc
        }
        .tui

    override def view(m: Wrapped[M, Ms]): RootNode =
      m.mode match
        case WrapMode.Live =>
          // Transparent pass-through — same frame the inner would draw.
          inner.view(m.inner)

        case WrapMode.Inspect =>
          given Theme = devTheme
          import TuiPrelude.*
          val w          = math.max(40, m.terminalWidth)
          val h          = math.max(12, m.terminalHeight)
          val panelWidth = math.max(20, w - 4)
          val panelRows  = math.max(3, h - 6)
          val title = TextNode(
            2.x,
            1.y,
            List(
              Text(
                "Devtools — ↑↓ select · Enter rewind · " +
                  formatToggleLabel(toggleKey) + " resume",
                Style(fg = devTheme.primary, bold = true, underline = true)
              )
            )
          )
          val panel = Panel.view(
            history = m.history,
            cursor = m.cursor,
            at = Coord(2.x, 3.y),
            width = panelWidth,
            visibleRows = panelRows,
            focused = true,
            title = "History"
          )
          RootNode(w, h, List(title, panel), None)

    override def toMsg(input: TuiPrelude.PromptLine): TuiPrelude.Result[WrapMsg[Ms]] =
      inner.toMsg(input).map(WrapMsg.Inner(_))

    /** Fake RuntimeCtx that the inner app sees. See class ScalaDoc. */
    private def innerCtx(real: RuntimeCtx[WrapMsg[Ms]]): RuntimeCtx[Ms] =
      new RuntimeCtx[Ms]:
        override def terminal: TerminalBackend = innerTerminal(real.terminal)
        override def config: TermFlowConfig    = real.config
        override def clock: Clock              = real.clock
        override def publish(cmd: Cmd[Ms]): Unit = cmd match
          case Cmd.GCmd(_) if paused && publishedWhilePaused.incrementAndGet() > MaxPublishedWhilePaused => ()
          case _ => real.publish(liftCmd(cmd))
        override private[tui] def publishTick(cmd: Cmd[Ms], onTaken: () => Unit): Unit =
          if paused then onTaken() else real.publishTick(liftCmd(cmd), onTaken)
        override def registerSub(sub: Sub[Ms]): Sub[Ms] =
          sub match
            case _: Sub.InputSub[?] =>
              // Capture but do not start — wrapper owns input flow and
              // feeds the inner from its own Sub.InputKey against the
              // real ctx (see `init`).
              sub
            case other =>
              // Non-input subs (Sub.Every timers, Sub.TerminalResize
              // polls, custom sources) keep working while wrapped. The
              // sub was constructed with `sink = fake`, so ticks land
              // on `fake.publish` which forwards to `real.publish` via
              // `liftCmd`. Start it eagerly and hand an adapter to the
              // real ctx so it's cancelled when the wrapped app exits.
              other.start()
              real.registerSub(adaptInnerSubForCleanup(other))
              other

    /**
     * Wrap a `Sub[Ms]` so the real ctx can take ownership of its
     * cleanup lifecycle. We only need `cancel` / `isActive` from the
     * real ctx's perspective — the inner has already been started via
     * its own `start()`, so the adapter's `start` is a no-op.
     */
    private def adaptInnerSubForCleanup(inner: Sub[Ms]): Sub[WrapMsg[Ms]] =
      new Sub[WrapMsg[Ms]]:
        override def isActive: Boolean = inner.isActive
        override def cancel(): Unit    = inner.cancel()

    /** Terminal that the inner sees: same dims and capabilities, real writer, empty reader. */
    private def innerTerminal(real: TerminalBackend): TerminalBackend = new TerminalBackend:
      override def reader: java.io.Reader                             = new java.io.StringReader("")
      override def writer: java.io.Writer                             = real.writer
      override def width: Int                                         = real.width
      override def height: Int                                        = real.height
      override def capabilities: Capabilities                         = real.capabilities
      override def close(): Unit                                      = ()
      override def onResize(listener: () => Unit): Option[() => Unit] = real.onResize(listener)

    /** Lift a Cmd[Ms] from the inner app into Cmd[WrapMsg[Ms]] for the real ctx. */
    private def liftCmd(cmd: Cmd[Ms]): Cmd[WrapMsg[Ms]] = cmd match
      case Cmd.NoCmd                     => Cmd.NoCmd
      case Cmd.Exit                      => Cmd.Exit
      case Cmd.GCmd(innerMsg)            => Cmd.GCmd(WrapMsg.Inner(innerMsg))
      case Cmd.TermFlowErrorCmd(err)     => Cmd.TermFlowErrorCmd(err)
      case Cmd.RequestAttention          => Cmd.RequestAttention
      case n: Cmd.Notify                 => n
      case fc: Cmd.FCmd[a, ?] @unchecked =>
        // Erasure-safe: Cmd.FCmd's second type parameter is always the
        // enclosing Cmd[Ms]'s Msg type. The @unchecked suppresses the
        // structural-type test warning since JVM can't see the Ms.
        Cmd.FCmd[a, WrapMsg[Ms]](
          task = fc.task,
          toCmd = (res: a) => liftCmd(fc.toCmd(res).asInstanceOf[Cmd[Ms]]),
          onEnqueue = fc.onEnqueue.map(m => WrapMsg.Inner(m.asInstanceOf[Ms]))
        )

    /** Pretty-print a toggle key for the Inspect banner. */
    private def formatToggleLabel(key: KeyDecoder.InputKey): String = key match
      case KeyDecoder.InputKey.Ctrl(c) => s"Ctrl+$c"
      case KeyDecoder.InputKey.Escape  => "Esc"
      case other                       => other.toString

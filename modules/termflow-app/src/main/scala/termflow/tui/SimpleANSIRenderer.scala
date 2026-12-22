package termflow.tui

import java.util.concurrent.atomic.AtomicBoolean

/**
 * Stateful [[TuiRenderer]] that wraps [[AnsiRenderer]] for incremental
 * frame painting against a [[TerminalBackend]].
 *
 * Holds the previous [[AnsiRenderer.RenderFrame]] in private state and
 * decides per call whether to emit a diff or a full repaint, threading
 * the result through the supplied [[RenderMetrics]].
 *
 * When the runtime supplies a non-empty `err`, the renderer overlays a
 * red, bold banner across the top row of the frame *before* diffing, so
 * the banner participates in the normal diff/repaint pipeline. The next
 * frame without `err` paints over the banner with the app's own view.
 *
 * Frames larger than the terminal are clipped to it, because the terminal
 * would wrap the excess onto rows the diff believes are unchanged.
 *
 * Lives in `termflow-app` because it depends on the app-layer types
 * `TuiRenderer`, `TermFlowError`, and `RenderMetrics`. The pure
 * `AnsiRenderer.{buildFrame, diff}` primitives stay in
 * `termflow-screen`, where they remain trivially unit-testable
 * without a backend.
 */
final case class SimpleANSIRenderer() extends TuiRenderer:
  private var lastFrame: Option[AnsiRenderer.RenderFrame] = None
  private val FullRepaintRowThreshold                     = 6
  private val repaintRequested                            = new AtomicBoolean(false)

  override private[tui] def requestRepaint(): Unit = repaintRequested.set(true)

  override def render(
    textNode: RootNode,
    err: Option[TermFlowError],
    terminal: TerminalBackend,
    renderMetrics: RenderMetrics
  ): Unit =
    // Read before the size, so a resize during this render repaints again in the next one.
    val repaint   = repaintRequested.getAndSet(false)
    val baseFrame = SimpleANSIRenderer.clip(AnsiRenderer.buildFrame(textNode), terminal.width, terminal.height)
    val currentFrame = err match
      case Some(e) => SimpleANSIRenderer.overlayErrorBanner(baseFrame, e)
      case None    => baseFrame
    val resized = repaint ||
      lastFrame.exists(prev => prev.width != currentFrame.width || prev.height != currentFrame.height)
    val depth = terminal.capabilities.colorDepth
    val ext   = terminal.capabilities.extendedStyles
    val initialDiff =
      if resized then AnsiRenderer.diff(None, currentFrame, depth, ext)
      else AnsiRenderer.diff(lastFrame, currentFrame, depth, ext)
    val shouldFullRepaint =
      resized || initialDiff.changedRows >= math.min(currentFrame.height, FullRepaintRowThreshold)
    val diffResult =
      if shouldFullRepaint then AnsiRenderer.diff(None, currentFrame, depth, ext)
      else initialDiff
    val ansi =
      if shouldFullRepaint then ANSI.clearScreen + ANSI.homeCursor + diffResult.ansi
      else diffResult.ansi
    if ansi.nonEmpty then
      terminal.write(ansi)
      terminal.flush()
    if renderMetrics.isEnabled then
      val bytes = ansi.getBytes("UTF-8").length
      renderMetrics.recordRender(diffResult.changedCells, bytes)
    lastFrame = Some(currentFrame)

object SimpleANSIRenderer:

  /** Cut `frame` down to the terminal size. An axis the terminal reports as 0 or less is unknown and left alone. */
  private def clip(frame: AnsiRenderer.RenderFrame, columns: Int, rows: Int): AnsiRenderer.RenderFrame =
    val width  = if columns > 0 then math.min(frame.width, columns) else frame.width
    val height = if rows > 0 then math.min(frame.height, rows) else frame.height
    if width == frame.width && height == frame.height then frame
    else
      val cells = frame.cells.take(height).map { row =>
        val clipped = row.take(width)
        val last    = clipped(width - 1)
        if last.width == 2 then clipped(width - 1) = last.copy(ch = ' ', width = 1, glyph = " ")
        clipped
      }
      val cursor =
        frame.cursor.map(c => Coord(XCoord(math.min(c.x.value, width)), YCoord(math.min(c.y.value, height))))
      AnsiRenderer.RenderFrame(width, height, cells, cursor)

  /**
   * Format a [[TermFlowError]] as the short, single-line text shown in the
   * runtime's error banner. Each run of line breaks or tabs becomes one space
   * and other control characters are removed. Public so apps that ship a custom
   * [[TuiRenderer]] can match the default's wording.
   */
  def formatErrorBanner(err: TermFlowError): String =
    val text = err match
      case TermFlowError.ConfigError(msg)    => s"Config error: $msg"
      case TermFlowError.ModelNotFound       => "Model not found"
      case TermFlowError.Unexpected(msg, _)  => s"Error: $msg"
      case TermFlowError.Validation(msg)     => s"Invalid input: $msg"
      case TermFlowError.CommandError(input) => s"Unrecognised command: $input"
      case TermFlowError.UnknownApp(name)    => s"Unknown app: $name"
    WCWidth.stripControls(text.replaceAll("[\\t\\v]+", " "))

  /**
   * Return a copy of `frame` with the top row replaced by a red, bold
   * banner that surfaces `err`. Truncates messages wider than the frame,
   * measured in terminal columns, with an ellipsis. If the
   * frame has no rows or zero width the original frame is returned
   * unchanged.
   */
  def overlayErrorBanner(
    frame: AnsiRenderer.RenderFrame,
    err: TermFlowError
  ): AnsiRenderer.RenderFrame =
    if frame.height <= 0 || frame.width <= 0 then frame
    else
      val text = formatErrorBanner(err)
      // Reserve one leading space; truncate with an ellipsis when the
      // message is wider than the remaining banner width.
      val budget = frame.width - 1
      val body =
        if WCWidth.stringWidth(text) <= budget then text
        else WCWidth.clipToCells(text, budget - 1) + "…"
      val style    = Style(fg = Color.White, bg = Color.Red, bold = true)
      val banner   = TextNode(XCoord(1), YCoord(1), List(Text(WCWidth.fitToCells(" " + body, frame.width), style)))
      val newRow   = AnsiRenderer.buildFrame(RootNode(frame.width, 1, List(banner), None)).cells(0)
      val newCells = frame.cells.clone()
      newCells(0) = newRow
      frame.copy(cells = newCells)

package termflow.tui

import java.util.concurrent.atomic.AtomicBoolean

/**
 * Stateful [[TuiRenderer]] that wraps [[AnsiRenderer]] for incremental
 * frame painting against a [[TerminalBackend]].
 *
 * Holds the previous [[AnsiRenderer.RenderFrame]] in private state and
 * emits a diff against it, threading the result through the supplied
 * [[RenderMetrics]]. The first frame, a frame of another size and a
 * requested repaint clear the screen and draw everything.
 *
 * When the runtime supplies a non-empty `err`, the renderer overlays a
 * red, bold banner across the top row of the frame *before* diffing, so
 * the banner participates in the normal diff/repaint pipeline. The next
 * frame without `err` paints over the banner with the app's own view.
 *
 * Frames larger than the terminal are clipped to it, because the terminal
 * would wrap the excess onto rows the diff believes are unchanged.
 *
 * The terminal's cursor is hidden while the frame has none.
 *
 * Lives in `termflow-app` because it depends on the app-layer types
 * `TuiRenderer`, `TermFlowError`, and `RenderMetrics`. The pure
 * `AnsiRenderer.{buildFrame, diff}` primitives stay in
 * `termflow-screen`, where they remain trivially unit-testable
 * without a backend.
 */
final case class SimpleANSIRenderer() extends TuiRenderer:
  private var lastFrame: Option[AnsiRenderer.RenderFrame] = None
  private val repaintRequested                            = new AtomicBoolean(false)

  override private[tui] def requestRepaint(): Unit = repaintRequested.set(true)

  override def render(
    textNode: RootNode,
    err: Option[TermFlowError],
    terminal: TerminalBackend,
    renderMetrics: RenderMetrics
  ): Unit =
    // Read before the size, so a resize during this render repaints again in the next one.
    val repaint = repaintRequested.getAndSet(false)
    val baseFrame = AnsiRenderer.buildFrame(
      textNode,
      SimpleANSIRenderer.limit(terminal.width),
      SimpleANSIRenderer.limit(terminal.height)
    )
    val currentFrame = err match
      case Some(e) => SimpleANSIRenderer.overlayErrorBanner(baseFrame, e)
      case None    => baseFrame
    // Clearing the screen can flicker, so only do it when what is on it is unknown.
    val previous =
      lastFrame.filter(p => !repaint && p.width == currentFrame.width && p.height == currentFrame.height)
    val diffResult = AnsiRenderer.diff(
      previous,
      currentFrame,
      terminal.capabilities.colorDepth,
      terminal.capabilities.extendedStyles
    )
    val clear = if previous.isEmpty then ANSI.clearScreen + ANSI.homeCursor else ""
    // Without a cursor in the frame, the terminal's own would stay visible where the drawing ended.
    val showsCursor = currentFrame.cursor.isDefined
    val cursorSwitch =
      if lastFrame.exists(_.cursor.isDefined == showsCursor) then ""
      else if showsCursor then ANSI.showCursor
      else ANSI.hideCursor
    val ansi = clear + cursorSwitch + diffResult.ansi
    if ansi.nonEmpty then
      terminal.write(ansi)
      terminal.flush()
    if renderMetrics.isEnabled then
      val bytes = ansi.getBytes("UTF-8").length
      renderMetrics.recordRender(diffResult.changedCells, bytes)
    lastFrame = Some(currentFrame)

object SimpleANSIRenderer:

  /** An axis the terminal reports as 0 or less is unknown, so it sets no limit. */
  private def limit(size: Int): Int = if size > 0 then size else Int.MaxValue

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

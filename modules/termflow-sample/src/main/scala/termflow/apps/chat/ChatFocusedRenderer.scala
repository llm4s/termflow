package termflow.apps.chat

import termflow.tui.*

/**
 * A chat-focused renderer that avoids full-screen repaint on prompt cursor movement.
 *
 * This keeps resize handling conservative, but for normal typing it relies on
 * frame diffing rather than treating every cursor move as a structural repaint.
 */
final case class ChatFocusedRenderer() extends TuiRenderer:
  private var lastFrame: Option[AnsiRenderer.RenderFrame] = None

  override def render(
    textNode: RootNode,
    err: Option[TermFlowError],
    terminal: TerminalBackend,
    renderMetrics: RenderMetrics
  ): Unit =
    val _            = (err, renderMetrics)
    val currentFrame = AnsiRenderer.buildFrame(textNode)
    val resized      = lastFrame.exists(prev => prev.width != currentFrame.width || prev.height != currentFrame.height)
    val fullAnsi =
      if resized then ANSI.clearScreen + ANSI.homeCursor + AnsiRenderer.diff(None, currentFrame).ansi
      else AnsiRenderer.diff(lastFrame, currentFrame).ansi

    if fullAnsi.nonEmpty then
      terminal.write(fullAnsi)
      terminal.flush()

    lastFrame = Some(currentFrame)

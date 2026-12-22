package termflow.tui.widgets

import termflow.tui.*

/**
 * Bottom-of-screen status bar with left / center / right sections.
 *
 * Produces a single-row `TextNode` exactly `width` cells wide. The three
 * sections are placed independently:
 *
 *   - left  — flush to the left edge
 *   - center — centered within the row
 *   - right — flush to the right edge
 *
 * If sections overlap because the row is too narrow, the renderer drops
 * sections in priority order `right → center → left`. An oversized `left`
 * is truncated to fit.
 *
 * The bar uses the theme's `primary` colour as its background and
 * `background` as the foreground by default — the classic "inverse-video
 * status line" look. Override the styling by constructing the `TextNode`
 * directly if you need something bespoke.
 *
 * {{{
 * given Theme = Theme.dark
 * StatusBar(
 *   left   = " ready",
 *   center = "editor.scala",
 *   right  = "L:42 ",
 *   width  = model.terminalWidth,
 *   at     = Coord(1.x, (model.terminalHeight).y)
 * )
 * }}}
 */
object StatusBar:

  def apply(
    left: String,
    center: String,
    right: String,
    width: Int,
    at: Coord = Coord(XCoord(1), YCoord(1))
  )(using theme: Theme): VNode =
    val row   = renderString(left, center, right, math.max(0, width))
    val style = Style(fg = theme.background, bg = theme.primary)
    TextNode(at.x, at.y, List(Text(row, style)))

  /**
   * Compose the three sections into a single padded string `width` cells wide.
   *
   * Exposed for tests and for callers that want to apply custom styling
   * rather than going through [[apply]].
   */
  def renderString(left: String, center: String, right: String, width: Int): String =
    if width <= 0 then ""
    else
      // Left section truncated to total width.
      val leftFit   = if WCWidth.stringWidth(left) > width then WCWidth.fitToCells(left, width) else left
      val leftWidth = WCWidth.stringWidth(leftFit)

      // Right section only if it doesn't overlap with left.
      val rightFit   = if WCWidth.stringWidth(right) > width - leftWidth then "" else right
      val rightStart = width - WCWidth.stringWidth(rightFit)

      // Center section only if it fits in the gap.
      val centerFit   = if WCWidth.stringWidth(center) > rightStart - leftWidth then "" else center
      val centerWidth = WCWidth.stringWidth(centerFit)
      val centerStart = math.min(math.max(leftWidth, (width - centerWidth) / 2), rightStart - centerWidth)

      leftFit + " " * (centerStart - leftWidth) +
        centerFit + " " * (rightStart - centerStart - centerWidth) + rightFit

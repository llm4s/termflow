package termflow.tui

/**
 * 1-based column coordinate.
 *
 * Opaque over `Int` to prevent accidental mixing with row coordinates. The
 * `TuiPrelude` package provides `2.x` syntax sugar for constructing these
 * at call sites.
 */
opaque type XCoord = Int
object XCoord:

  /** Construct an `XCoord` from a raw 1-based column. */
  def apply(value: Int): XCoord = value

  extension (x: XCoord)

    /** Unwrap to the raw 1-based column. */
    def value: Int = x

    /** Shift right by `dx` columns. */
    def +(dx: Int): XCoord = x + dx

    /** Shift left by `dx` columns. */
    def -(dx: Int): XCoord = x - dx

/**
 * 1-based row coordinate.
 *
 * Opaque over `Int`; see [[XCoord]] for rationale. Construct at call sites
 * with `3.y` via the `TuiPrelude` extension.
 */
opaque type YCoord = Int
object YCoord:

  /** Construct a `YCoord` from a raw 1-based row. */
  def apply(value: Int): YCoord = value

  extension (y: YCoord)

    /** Unwrap to the raw 1-based row. */
    def value: Int = y

    /** Shift down by `dy` rows. */
    def +(dy: Int): YCoord = y + dy

    /** Shift up by `dy` rows. */
    def -(dy: Int): YCoord = y - dy

/** An `(x, y)` cell position on the terminal, 1-based. */
final case class Coord(x: XCoord, y: YCoord)

object ANSI:
  val saveCursor     = "\u001b[s"
  val restoreCursor  = "\u001b[u"
  val enterAltBuffer = "\u001b[?1049h"
  val exitAltBuffer  = "\u001b[?1049l"
  val clearScreen    = "\u001b[2J"
  val homeCursor     = "\u001b[H"
  val hideCursor     = "\u001b[?25l"
  val showCursor     = "\u001b[?25h"

  private[tui] val disableAutoWrap = "\u001b[?7l"
  private[tui] val enableAutoWrap  = "\u001b[?7h"

  /**
   * xterm bracketed-paste mode on. Pasted text arrives as
   *  `ESC [ 200 ~ ... ESC [ 201 ~`, decoded into a single
   *  [[KeyDecoder.InputKey.Paste]].
   */
  val enableBracketedPaste  = "\u001b[?2004h"
  val disableBracketedPaste = "\u001b[?2004l"

  /**
   * Enable button-event mouse tracking (`?1002`) plus SGR coordinate
   * encoding (`?1006`). With this combo the terminal sends
   * `CSI < button ; col ; row M/m` for every press, release, drag, and
   * scroll-wheel event, decoded into [[KeyDecoder.InputKey.Mouse]].
   *
   * `?1003` (any-event tracking — bare `Move` events) is intentionally
   * left off. It floods the input stream with motion bytes that are
   * rarely useful for TUIs and that cost real CPU on the decode path.
   */
  val enableMouse  = "\u001b[?1006h\u001b[?1002h"
  val disableMouse = "\u001b[?1002l\u001b[?1006l"

object AnsiRenderer:
  private val reset = "\u001b[0m"

  /**
   * One cell on the rendered terminal grid.
   *
   * @param ch    The leading UTF-16 code unit. Kept for legacy callers
   *              and tests that inspect the grid one char at a time.
   * @param style Foreground / background / SGR attributes.
   * @param width Display width in cells: `1` for the typical narrow cell,
   *              `2` for an East Asian Wide / Fullwidth glyph (the next
   *              cell is a continuation), or `0` for a continuation cell
   *              that exists only to absorb the second column of a wide
   *              glyph emitted in the previous cell. The diff loop honours
   *              `width = 0` cells by *not* emitting their `glyph`, since the
   *              terminal already advanced past that column when the wide
   *              char was written.
   * @param glyph Full glyph text to emit for the cell. This is identical
   *              to `ch.toString` for BMP characters, but preserves
   *              supplementary code points such as emoji.
   */
  final case class RenderCell(ch: Char, style: Style, width: Int = 1, glyph: String = ""):
    /** Text to emit: never a control character, and a space if nothing else is left, so the column stays filled. */
    def renderedGlyph: String =
      val text = WCWidth.stripControls(if glyph.nonEmpty then glyph else ch.toString)
      if text.isEmpty then " " else text
  final case class RenderFrame(
    width: Int,
    height: Int,
    cells: Array[Array[RenderCell]],
    cursor: Option[Coord]
  )
  final case class DiffResult(ansi: String, changedCells: Int, changedRows: Int)
  final private case class VisibleInput(text: String, cursorIndex: Int, width: Int)
  private val blankCell  = RenderCell(' ', Style(), 1, " ")
  private val eraseToEnd = "\u001b[K"

  def moveTo(x: XCoord, y: YCoord): String =
    s"\u001b[${y.value};${x.value}H"

  def moveTo(c: Coord): String =
    s"\u001b[${c.y.value};${c.x.value}H"

  /**
   * Emit an SGR sequence for `c` at the given color depth, downgrading to
   * the closest representable color when the depth is lower than what `c`
   * carries. Returns `""` for `Color.Default` and for `ColorDepth.Mono`.
   *
   * Public-API contract: same return shape as the previous internal helper
   * for the basic 8 colors at any depth >= Ansi8 - existing goldens and
   * snapshot tests stay valid.
   */
  private[tui] def colorToAnsi(c: Color, isBg: Boolean, depth: ColorDepth): String =
    if depth == ColorDepth.Mono then ""
    else
      c match
        case Color.Default => ""
        case named if Color.namedRgb.contains(named) =>
          encodeNamed(named, isBg, depth)
        case Color.Indexed(n) =>
          val nn = math.max(0, math.min(255, n))
          depth match
            case ColorDepth.Indexed256 | ColorDepth.Truecolor =>
              val prefix = if isBg then 48 else 38
              s"\u001b[$prefix;5;${nn}m"
            case ColorDepth.Ansi16 | ColorDepth.Ansi8 =>
              val (r, g, b) = Color.indexedToRgb(nn)
              encodeNamed(downgradeRgb(r, g, b, depth), isBg, depth)
            case ColorDepth.Mono => ""
        case Color.Rgb(r, g, b) =>
          val rr = math.max(0, math.min(255, r))
          val gg = math.max(0, math.min(255, g))
          val bb = math.max(0, math.min(255, b))
          depth match
            case ColorDepth.Truecolor =>
              val prefix = if isBg then 48 else 38
              s"\u001b[$prefix;2;$rr;$gg;${bb}m"
            case ColorDepth.Indexed256 =>
              val n      = Color.nearestIndexed(rr, gg, bb)
              val prefix = if isBg then 48 else 38
              s"\u001b[$prefix;5;${n}m"
            case ColorDepth.Ansi16 | ColorDepth.Ansi8 =>
              encodeNamed(downgradeRgb(rr, gg, bb, depth), isBg, depth)
            case ColorDepth.Mono => ""
        case _ => ""

  private def downgradeRgb(r: Int, g: Int, b: Int, depth: ColorDepth): Color =
    if depth == ColorDepth.Ansi16 then Color.nearestAnsi16(r, g, b)
    else Color.nearestAnsi8(r, g, b)

  private def encodeNamed(c: Color, isBg: Boolean, depth: ColorDepth): String =
    val baseFg = if isBg then 40 else 30
    c match
      case Color.Black   => s"\u001b[${baseFg + 0}m"
      case Color.Red     => s"\u001b[${baseFg + 1}m"
      case Color.Green   => s"\u001b[${baseFg + 2}m"
      case Color.Yellow  => s"\u001b[${baseFg + 3}m"
      case Color.Blue    => s"\u001b[${baseFg + 4}m"
      case Color.Magenta => s"\u001b[${baseFg + 5}m"
      case Color.Cyan    => s"\u001b[${baseFg + 6}m"
      case Color.White   => s"\u001b[${baseFg + 7}m"
      case bright =>
        if depth == ColorDepth.Ansi8 then encodeNamed(brightToBase(bright), isBg, depth)
        else
          val brightBase = if isBg then 100 else 90
          s"\u001b[${brightBase + brightOffset(bright)}m"

  private def brightToBase(c: Color): Color = c match
    case Color.BrightBlack   => Color.Black
    case Color.BrightRed     => Color.Red
    case Color.BrightGreen   => Color.Green
    case Color.BrightYellow  => Color.Yellow
    case Color.BrightBlue    => Color.Blue
    case Color.BrightMagenta => Color.Magenta
    case Color.BrightCyan    => Color.Cyan
    case Color.BrightWhite   => Color.White
    case other               => other

  private def brightOffset(c: Color): Int = c match
    case Color.BrightBlack   => 0
    case Color.BrightRed     => 1
    case Color.BrightGreen   => 2
    case Color.BrightYellow  => 3
    case Color.BrightBlue    => 4
    case Color.BrightMagenta => 5
    case Color.BrightCyan    => 6
    case Color.BrightWhite   => 7
    case _                   => 0

  private[tui] def styleToAnsi(s: Style, depth: ColorDepth): String =
    styleToAnsi(s, depth, extendedStyles = true)

  private[tui] def styleToAnsi(s: Style, depth: ColorDepth, extendedStyles: Boolean): String =
    val b = new StringBuilder
    if s.bold then b.append("\u001b[1m")
    if s.underline then b.append("\u001b[4m")
    if extendedStyles then
      // SGR ordering follows the canonical xterm sequence so terminals that
      // only honour a subset still see the supported codes contiguously.
      if s.dim then b.append("\u001b[2m")
      if s.italic then b.append("\u001b[3m")
      if s.blink then b.append("\u001b[5m")
      if s.reverse then b.append("\u001b[7m")
      if s.strikethrough then b.append("\u001b[9m")
    // Without SGR 7, swap the colours here; with no colour to swap, underline.
    val swap = s.reverse && !extendedStyles
    val fg   = colorToAnsi(if swap then s.bg else s.fg, isBg = false, depth)
    val bg   = colorToAnsi(if swap then s.fg else s.bg, isBg = true, depth)
    if swap && bg.isEmpty && !s.underline then b.append("\u001b[4m")
    b.append(fg).append(bg)
    b.toString

  def clearPatch: String =
    ANSI.clearScreen

  def clear()(using terminal: TerminalBackend): Unit =
    terminal.write(clearPatch)

  /**
   * Resolve `root.layout` (if any) using the frame's `(width, height)` as
   * the available size budget. The resolution starts at `(1, 1)` so layouts
   * fill the whole frame; apps that want a margin should wrap their layout
   * in an outer `Column`/`Row` with a `Spacer`.
   */
  private[tui] def layoutChildren(root: RootNode): List[VNode] =
    root.layout match
      case Some(layout) =>
        Layout.resolveTo(
          layout,
          at = Coord(XCoord(1), YCoord(1)),
          availableWidth = math.max(0, root.width),
          availableHeight = math.max(0, root.height)
        )
      case None => Nil

  private def visibleInput(inp: InputNode, rootWidth: Int): VisibleInput =
    val clampedCursor =
      if inp.cursor >= 0 && inp.cursor <= inp.prompt.length then inp.cursor
      else inp.prompt.length

    val requestedWidth =
      if inp.lineWidth > 0 then inp.lineWidth
      else math.max(1, WCWidth.stringWidth(inp.prompt) + 1)

    val remainingWidth = math.max(1, rootWidth - inp.x.value + 1)
    val width          = math.max(1, math.min(requestedWidth, remainingWidth))
    val prefixLength   = math.max(0, math.min(inp.prefixLength, inp.prompt.length))
    // `width` is a cell budget, so clip the fixed prefix and scroll the
    // editable suffix by rendered cell width — not UTF-16 length. Otherwise
    // CJK/emoji input overflows the declared input width or scrolls past the
    // cursor, even though cursor placement below already uses WCWidth.
    val fixedPrefix    = WCWidth.clipToCells(inp.prompt.take(prefixLength), width)
    val prefixCells    = WCWidth.stringWidth(fixedPrefix)
    val suffix         = inp.prompt.drop(prefixLength)
    val availableCells = math.max(0, width - prefixCells)
    val suffixCursor   = math.max(0, clampedCursor - prefixLength)
    val suffixStart =
      if availableCells == 0 then 0
      else
        val suffixCells           = WCWidth.stringWidth(suffix)
        val cursorCell            = WCWidth.stringWidth(suffix.take(suffixCursor))
        val maxStartCell          = math.max(0, suffixCells - availableCells)
        val preferredRightContext = math.min(2, math.max(0, availableCells - 1))
        val desiredStartCell      = cursorCell - availableCells + preferredRightContext + 1
        val startCell             = math.max(0, math.min(maxStartCell, desiredStartCell))
        // Marks of a glyph that was scrolled off go with it, or they would join the prefix.
        if startCell == 0 then 0 else WCWidth.skipZeroWidth(suffix, WCWidth.charIndexAtCell(suffix, startCell))
    val visibleSuffix =
      if availableCells == 0 then ""
      else WCWidth.clipToCells(suffix.drop(suffixStart), availableCells)
    val visibleText =
      val text  = fixedPrefix + visibleSuffix
      val cells = WCWidth.stringWidth(text)
      if cells >= width then text
      else text + (" " * (width - cells))

    // Cursor column = sum of WCWidth across visible characters up to the
    // cursor's char index. This makes wide-char input (CJK, emoji) and
    // combining-mark sequences land the hardware cursor at the right
    // visual column, not the character count.
    val cursorCharIndex =
      if clampedCursor <= prefixLength then clampedCursor
      else fixedPrefix.length + math.max(0, suffixCursor - suffixStart)
    val unclampedCursorColumn =
      WCWidth.stringWidth(visibleText.take(math.max(0, cursorCharIndex)))
    val cursorLimit =
      if inp.x.value + width <= rootWidth then width
      else width - 1
    val cursorIndex = math.max(0, math.min(cursorLimit, unclampedCursorColumn))
    VisibleInput(visibleText, cursorIndex, width)

  /**
   * Build a full terminal frame from a root node for diff-based rendering.
   *
   * The frame grows beyond the size of `root` to fit its children, but not beyond
   * `maxWidth` and `maxHeight`: pass the terminal size, so that long text costs little.
   */
  def buildFrame(root: RootNode, maxWidth: Int = Int.MaxValue, maxHeight: Int = Int.MaxValue): RenderFrame =
    def nodeExtents(node: VNode): (Int, Int) = node match
      case TextNode(x, y, segments, _) =>
        val textWidth = segments.foldLeft(0)((acc, seg) => acc + WCWidth.stringWidth(seg.txt))
        val right     = x.value + math.max(0, textWidth - 1)
        (right, y.value)

      case BoxNode(x, y, w, h, children, _, _, _) =>
        val boxRight = x.value + math.max(0, w - 1)
        val boxBot   = y.value + math.max(0, h - 1)
        children.foldLeft((boxRight, boxBot)) { case ((mx, my), child) =>
          val (cx, cy) = nodeExtents(child)
          (math.max(mx, cx), math.max(my, cy))
        }

      case in: InputNode =>
        (in.x.value + in.width - 1, in.y.value)

    val (contentMaxX, contentMaxY) =
      root.children.foldLeft((1, 1)) { case ((mx, my), node) =>
        val (nx, ny) = nodeExtents(node)
        (math.max(mx, nx), math.max(my, ny))
      }

    val visibleInputOpt = root.input.map(inp => visibleInput(inp, root.width))

    val (inputMaxX, inputMaxY) =
      root.input match
        case Some(inp) =>
          val visible = visibleInputOpt.get
          (inp.x.value + math.max(0, visible.width - 1), inp.y.value)
        case None => (1, 1)

    val width  = math.max(1, math.min(maxWidth, math.max(root.width, math.max(contentMaxX, inputMaxX))))
    val height = math.max(1, math.min(maxHeight, math.max(root.height, math.max(contentMaxY, inputMaxY))))
    val cells  = Array.fill(height, width)(blankCell)
    var cursor: Option[Coord] = None

    // Overwriting one half of a wide glyph blanks the other, so a lead (width 2) is always followed by its
    // continuation (width 0). Drawing a wide glyph itself is safe: its lead clears any old continuation first.
    def putCell(x1: Int, y1: Int, cell: RenderCell): Unit =
      val x = x1 - 1
      val y = y1 - 1
      if x >= 0 && x < width && y >= 0 && y < height then
        val row = cells(y)
        val old = row(x)
        if old.width == 0 then row(x - 1) = RenderCell(' ', old.style, 1, " ")
        else if old.width == 2 then row(x + 1) = RenderCell(' ', old.style, 1, " ")
        row(x) = cell

    def drawString(x: Int, y: Int, raw: String, style: Style): Unit =
      val str               = WCWidth.expandTabs(raw)
      var col               = x
      var i                 = 0
      var lastGlyphCol: Int = -1
      // One column further than the frame, for the combining marks of the glyph in the last column.
      while i < str.length && col <= width + 1 do
        val cp = str.codePointAt(i)
        val w  = WCWidth.widthAt(str, i)
        if w == 2 && (col < 1 || col >= width) then
          // At most one half is inside the frame: draw it as a blank.
          putCell(col, y, RenderCell(' ', style, 1, " "))
          putCell(col + 1, y, RenderCell(' ', style, 1, " "))
          lastGlyphCol = -1
          col += 2
        else if w == 2 then
          val glyph = new String(Character.toChars(cp))
          putCell(col, y, RenderCell(glyph.charAt(0), style, 2, glyph))
          putCell(col + 1, y, RenderCell(' ', style, 0, ""))
          lastGlyphCol = col
          col += 2
        else if w == 1 then
          val glyph = str.substring(i, i + java.lang.Character.charCount(cp))
          putCell(col, y, RenderCell(glyph.charAt(0), style, 1, glyph))
          lastGlyphCol = col
          col += 1
        // Other control characters are dropped: the terminal would act on them.
        // Combining marks / variation selectors / zero-width:
        // attach them to the previous visible glyph so emoji presentation
        // sequences like U+2764 U+FE0F survive into the emitted cell text.
        //
        // Bounds-check the target cell explicitly: the leading glyph may have
        // landed off-grid (e.g. an overlay child or overflowing layout drawn
        // beyond the frame the grid was sized for), in which case `putCell`
        // silently dropped it but `lastGlyphCol` still points past the array.
        // Indexing `cells` directly there throws ArrayIndexOutOfBounds and
        // crashes the whole render loop.
        else if lastGlyphCol >= 1 && !Character.isISOControl(cp) then
          val gx = lastGlyphCol - 1
          val gy = y - 1
          if gy >= 0 && gy < height && gx >= 0 && gx < width then
            val prev  = cells(gy)(gx)
            val extra = str.substring(i, i + java.lang.Character.charCount(cp))
            cells(gy)(gx) = prev.copy(glyph = prev.renderedGlyph + extra)
        i += java.lang.Character.charCount(cp)

    def drawBorder(x: Int, y: Int, w: Int, h: Int, style: Style, chars: BorderChars): Unit =
      if w > 0 && h > 0 then
        var dx = 0
        while dx < w do
          putCell(x + dx, y, RenderCell(chars.horizontal, style))
          if h > 1 then putCell(x + dx, y + h - 1, RenderCell(chars.horizontal, style))
          dx += 1

        var dy = 0
        while dy < h do
          putCell(x, y + dy, RenderCell(chars.vertical, style))
          if w > 1 then putCell(x + w - 1, y + dy, RenderCell(chars.vertical, style))
          dy += 1

        putCell(x, y, RenderCell(chars.topLeft, style))
        if w > 1 then putCell(x + w - 1, y, RenderCell(chars.topRight, style))
        if h > 1 then putCell(x, y + h - 1, RenderCell(chars.bottomLeft, style))
        if w > 1 && h > 1 then putCell(x + w - 1, y + h - 1, RenderCell(chars.bottomRight, style))

    def drawNode(node: VNode): Unit = node match
      case TextNode(x, y, segments, _) =>
        var col = x.value
        segments.foreach { case Text(str, style) =>
          drawString(col, y.value, str, style)
          col += WCWidth.stringWidth(str)
        }

      case BoxNode(x, y, w, h, children, style, chars, _) =>
        if style.border then drawBorder(x.value, y.value, w, h, Style(fg = style.fg), chars)
        children.foreach(drawNode)

      case _: InputNode =>
        ()

    root.children.foreach(drawNode)

    // Resolve any RootNode-level layout into the cell grid using the
    // frame's (width, height) as the size budget. Layouts that include
    // Layout.Fill children expand here at render time.
    layoutChildren(root).foreach(drawNode)

    val anyModalOverlay = root.overlays.exists(_.inputCapture == InputCapture.Modal)

    if !anyModalOverlay then
      root.input.foreach { inp =>
        val visible = visibleInput(inp, root.width)
        drawString(inp.x.value, inp.y.value, visible.text, inp.style)
        cursor = Some(Coord(inp.x + visible.cursorIndex, inp.y))
      }

    // Composite overlays bottom-to-top. Each overlay's children are
    // translated by the resolved position so callers author them in
    // overlay-local coordinates (1.x / 1.y is the overlay's top-left).
    //
    // Before drawing the children we wipe the overlay's rectangle with
    // blank cells so anything beneath is opaquely occluded — without this,
    // the box border draws but the interior leaks the panels behind it.
    root.overlays.foreach { o =>
      val (ox, oy) = OverlayPosition.resolve(o.position, o.width, o.height, root.width, root.height)
      val dx       = ox.value - 1
      val dy       = oy.value - 1
      var fy       = 0
      while fy < o.height do
        var fx = 0
        while fx < o.width do
          putCell(ox.value + fx, oy.value + fy, blankCell)
          fx += 1
        fy += 1
      o.children.foreach(child => drawNode(Layout.translate(child, dx, dy)))
      o.input.foreach { in =>
        val translated: InputNode = in.copy(x = in.x + dx, y = in.y + dy)
        val visible               = visibleInput(translated, root.width)
        drawString(translated.x.value, translated.y.value, visible.text, translated.style)
        cursor = Some(Coord(translated.x + visible.cursorIndex, translated.y))
      }
    }

    val visibleCursor =
      cursor.map(c => Coord(XCoord(math.min(c.x.value, maxWidth)), YCoord(math.min(c.y.value, maxHeight))))
    RenderFrame(width, height, cells, visibleCursor)

  /**
   * Whether a terminal can be trusted to draw the cell one column wide.
   *
   * Terminals disagree about the width of other glyphs (ambiguous width, new emoji,
   * joined sequences). A wrong width moves the rest of a run, so a row that holds or
   * held such a glyph is erased and redrawn whole, and an error cannot outlive the
   * next change of the row. It also means a changed run never cuts a wide glyph.
   */
  private def isPlain(cell: RenderCell): Boolean =
    val ch = if cell.glyph.isEmpty then cell.ch else cell.glyph.charAt(0)
    cell.width == 1 && cell.glyph.length <= 1 &&
    ((ch >= ' ' && ch <= '~') || (ch >= '\u2500' && ch <= '\u259f')) // ASCII, box drawing, block elements

  /** Diff two frames and emit only changed runs of cells plus cursor movement. */
  def diff(prev: Option[RenderFrame], current: RenderFrame): DiffResult =
    diff(prev, current, ColorDepth.Ansi8, extendedStyles = true)

  /** Diff two frames at the given color depth. */
  def diff(prev: Option[RenderFrame], current: RenderFrame, depth: ColorDepth): DiffResult =
    diff(prev, current, depth, extendedStyles = true)

  /** Diff two frames honouring color depth and extended SGR capability. */
  def diff(
    prev: Option[RenderFrame],
    current: RenderFrame,
    depth: ColorDepth,
    extendedStyles: Boolean
  ): DiffResult =
    def cellAt(frame: Option[RenderFrame], row: Int, col: Int): RenderCell =
      frame match
        case Some(f) if row < f.height && col < f.width => f.cells(row)(col)
        case _                                          => blankCell

    val out               = new StringBuilder
    val maxH              = math.max(prev.map(_.height).getOrElse(0), current.height)
    val maxW              = math.max(prev.map(_.width).getOrElse(0), current.width)
    var changedCellsCount = 0
    var changedRowsCount  = 0

    def appendRepaintedRow(row: Int): Unit =
      // A glyph drawn wider than expected must not push the row's end onto the next row. But with wrapping
      // off, some terminals put a combining mark meant for the last column on the cell before it.
      val noWrap = row < current.height && !current.cells(row).forall(isPlain) &&
        current.cells(row).takeRight(2).forall(c => c.glyph.codePointCount(0, c.glyph.length) <= 1)
      if noWrap then out.append(ANSI.disableAutoWrap)
      out.append(moveTo(XCoord(1), YCoord(row + 1)))
      out.append("\u001b[2K")
      var col = 0
      while col < current.width do
        val cell = cellAt(Some(current), row, col)
        if cell == blankCell then col += 1
        else
          out.append(moveTo(XCoord(col + 1), YCoord(row + 1)))
          var cursor = col
          while cursor < current.width && cellAt(Some(current), row, cursor) != blankCell do
            val style = cellAt(Some(current), row, cursor).style
            out.append(reset).append(styleToAnsi(style, depth, extendedStyles))
            var j = cursor
            while j < current.width &&
              cellAt(Some(current), row, j) != blankCell &&
              cellAt(Some(current), row, j).style == style
            do
              // Wide-char continuation cells (width = 0) carry the same
              // style as their leading wide cell but no glyph of their own
              // — the terminal already advanced its cursor past that
              // column when the wide glyph was emitted.
              if cellAt(Some(current), row, j).width != 0 then out.append(cellAt(Some(current), row, j).renderedGlyph)
              j += 1
            cursor = j
          col = cursor
      out.append(reset)
      if noWrap then out.append(ANSI.enableAutoWrap)

    /** Write only the changed cells of a row whose cells are all plain, before and after. */
    def appendChangedRuns(row: Int, old: Array[RenderCell], cells: Array[RenderCell]): Unit =
      val last      = cells.indices.lastIndexWhere(i => cells(i) != old(i))
      val blankFrom = cells.lastIndexWhere(_ != blankCell) + 1
      var written   = -1 // column after the last one written, where the cursor is
      var active    = Option.empty[Style]

      def setStyle(style: Style): Unit =
        if !active.contains(style) then
          out.append(reset).append(styleToAnsi(style, depth, extendedStyles))
          active = Some(style)

      def write(cell: RenderCell): Unit =
        setStyle(cell.style)
        out.append(cell.renderedGlyph)

      var col = 0
      while col <= last do
        if cells(col) == old(col) then col += 1
        else
          if col != written then
            val move = moveTo(XCoord(col + 1), YCoord(row + 1))
            // Rewriting a short unchanged gap can take fewer bytes than moving over it.
            val rewriteGap = written >= 0 && col - written < move.length && {
              val gap = cells.slice(written, col)
              gap.forall(c => active.contains(c.style)) &&
              gap.map(c => if c.renderedGlyph.head < 0x80 then 1 else 3).sum < move.length
            }
            if rewriteGap then cells.slice(written, col).foreach(write) else out.append(move)
          if col >= blankFrom && last - col >= eraseToEnd.length then
            // Erasing fills with the current background, so the style is reset first.
            setStyle(blankCell.style)
            out.append(eraseToEnd)
            col = last + 1
          else
            write(cells(col))
            col += 1
            written = col
      out.append(reset)

    // A frame of another size may mean a terminal of another size, where a column of the old frame can be gone.
    val sameSize = prev.filter(p => p.width == current.width && p.height == current.height)

    var row = 0
    while row < maxH do
      var rowChanged = false
      var col        = 0
      while col < maxW do
        if cellAt(prev, row, col) != cellAt(Some(current), row, col) then
          rowChanged = true
          changedCellsCount += 1
        col += 1
      if rowChanged then
        changedRowsCount += 1
        sameSize.map(_.cells(row)) match
          case Some(old) if old.forall(isPlain) && current.cells(row).forall(isPlain) =>
            appendChangedRuns(row, old, current.cells(row))
          case _ => appendRepaintedRow(row)
      row += 1

    val prevCursor = prev.flatMap(_.cursor)
    // Place the hardware cursor if content changed, or cursor itself moved.
    // This preserves editing position without emitting output on identical frames.
    if changedCellsCount > 0 || prevCursor != current.cursor then current.cursor.foreach(c => out.append(moveTo(c)))

    DiffResult(out.toString, changedCellsCount, changedRowsCount)

  def renderDiff(prev: Option[RenderFrame], current: RenderFrame): String =
    diff(prev, current, ColorDepth.Ansi8, extendedStyles = true).ansi

  def renderDiff(prev: Option[RenderFrame], current: RenderFrame, depth: ColorDepth): String =
    diff(prev, current, depth, extendedStyles = true).ansi

  def renderDiff(
    prev: Option[RenderFrame],
    current: RenderFrame,
    depth: ColorDepth,
    extendedStyles: Boolean
  ): String =
    diff(prev, current, depth, extendedStyles).ansi

package termflow.tui

/**
 * Small terminal for checking what a renderer's output leaves on screen.
 *
 * It keeps the behaviours a partial update can trip over: overwriting half of a
 * wide glyph blanks the other half, erasing uses the current background, and
 * after the last column the cursor waits there and the next glyph wraps. With
 * wrapping off the cursor only stops there, so a combining mark written next lands
 * on the cell before, as `screen` does it.
 * U+FE0F widens a one-cell symbol that has an emoji form, as modern terminals do.
 * An escape sequence it does not know fails the test.
 *
 * @param widthOf Columns this terminal gives a code point, which need not agree with [[WCWidth]].
 */
final class TerminalEmulator(width: Int, height: Int, widthOf: Int => Int = WCWidth.codePointWidth):
  import TerminalEmulator.*

  private val cells       = Array.fill(height, width)(Blank)
  private var x           = 0
  private var y           = 0
  private var pendingWrap = false
  private var autoWrap    = true
  private var sgr         = Map.empty[String, String]

  /** Times a glyph went to the next row because the one before it filled the last column. */
  var wraps: Int = 0

  def cursor: Coord                = Coord(XCoord(x + 1), YCoord(y + 1))
  def screen: Vector[Vector[Cell]] = cells.iterator.map(_.toVector).toVector

  /** The glyphs of a 1-based row, with nothing for the second half of a wide one. */
  def rowText(row: Int): String = cells(row - 1).map(_.glyph).mkString

  def write(ansi: String): Unit =
    var i = 0
    while i < ansi.length do
      if ansi.startsWith("\u001b[", i) then
        val end = ansi.indexWhere(_.isLetter, i)
        command(ansi.substring(i + 2, end), ansi.charAt(end))
        i = end + 1
      else
        val cp = ansi.codePointAt(i)
        print(cp)
        i += Character.charCount(cp)

  private def command(params: String, letter: Char): Unit = (letter, params) match
    case ('H', _) =>
      val at = if params.isEmpty then Array(1, 1) else params.split(';').map(_.toInt)
      y = math.min(at(0), height) - 1
      x = math.min(at(1), width) - 1
      pendingWrap = false
    case ('J', "2")        => for row <- 0 until height do erase(row, 0)
    case ('K', "2")        => erase(y, 0)
    case ('K', "")         => erase(y, x)
    case ('m', _)          => style(params)
    case ('h' | 'l', "?7") => autoWrap = letter == 'h'
    case _                 => throw new AssertionError(s"unknown sequence: ESC [ $params $letter")

  private def style(params: String): Unit =
    val code = params.takeWhile(_ != ';').toInt
    code match
      case 0                                                   => sgr = Map.empty
      case c if (c >= 30 && c <= 38) || (c >= 90 && c <= 97)   => sgr += "fg"   -> params
      case c if (c >= 40 && c <= 48) || (c >= 100 && c <= 107) => sgr += "bg"   -> params
      case _                                                   => sgr += params -> ""

  private def erase(row: Int, from: Int): Unit =
    for col <- from until width do put(row, col, Cell(" ", sgr.filter(_._1 == "bg")))

  /** Set one cell, blanking the other half of a wide glyph it cuts. */
  private def put(row: Int, col: Int, cell: Cell): Unit =
    val line = cells(row)
    if line(col).glyph.isEmpty then line(col - 1) = line(col - 1).copy(glyph = " ")
    if col + 1 < width && line(col + 1).glyph.isEmpty then line(col + 1) = line(col + 1).copy(glyph = " ")
    line(col) = cell

  private def print(cp: Int): Unit =
    val w     = widthOf(cp)
    val glyph = Character.toString(cp)
    if w == 0 then
      // A mark joins the glyph before the cursor, or the last column's while the cursor waits there.
      val col    = if pendingWrap then x else math.max(0, x - 1)
      val base   = if cells(y)(col).glyph.isEmpty then col - 1 else col
      val before = cells(y)(base).glyph
      cells(y)(base) = cells(y)(base).copy(glyph = before + glyph)
      if cp == 0xfe0f && base == col && !pendingWrap && WCWidth.stringWidth(before + glyph) == 2 then
        put(y, x, Cell(" ", sgr))
        cells(y)(x) = Cell("", sgr)
        if x + 1 < width then x += 1 else pendingWrap = autoWrap
    else
      if autoWrap && (pendingWrap || x + w > width) then
        wraps += 1
        x = 0
        if y < height - 1 then y += 1
        else
          for row <- 1 until height do cells(row - 1) = cells(row)
          cells(height - 1) = Array.fill(width)(Blank)
      pendingWrap = false
      // Without wrapping, a wide glyph that does not fit ends in the last column.
      x = math.min(x, width - w)
      put(y, x, Cell(glyph, sgr))
      if w == 2 then
        put(y, x + 1, Cell(" ", sgr))
        cells(y)(x + 1) = Cell("", sgr)
      if x + w < width then x += w
      else
        x = width - 1
        pendingWrap = autoWrap

object TerminalEmulator:
  /** `glyph` is empty for the second half of a wide glyph. */
  final case class Cell(glyph: String, sgr: Map[String, String])
  private val Blank = Cell(" ", Map.empty)

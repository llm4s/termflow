package termflow.tui

/**
 * Display-width calculator for Unicode code points and strings, mirroring
 * the venerable `wcwidth` API by Markus Kuhn.
 *
 * Returns the number of terminal cells a code point occupies:
 *   - `-1` for control characters (the caller decides what to do)
 *   - `0`  for combining marks, invisible format characters such as the
 *          zero-width joiner, and Hangul vowels and final consonants, which
 *          join the leading consonant
 *   - `1`  for the common case of narrow / latin / typical text
 *   - `2`  for East Asian Wide / Fullwidth characters, which include the
 *          emoji that are shown in colour by default
 *
 * The ranges are in `WidthTables`, which `scripts/generate_width_tables.py`
 * generates from the Unicode version named there.
 *
 * [[stringWidth]] and the other functions on strings also count an emoji
 * style sequence, such as `❤` followed by U+FE0F, as 2. Other sequences are
 * the sum of their code points, so an emoji with a skin tone or joined by
 * U+200D measures wider than many terminals draw it.
 *
 * A code point above `0xFFFF`, as most emoji are, does not fit in one `Char`:
 * use [[codePointWidth]] or [[stringWidth]] for it, not [[charWidth]].
 *
 * Ambiguous-width characters (UAX #11 category A) always have width 1, as in
 * most terminals. They include the box-drawing characters, so a terminal set
 * to show them two cells wide misaligns every border.
 */
object WCWidth:

  /**
   * Display width of a single Unicode code point. Returns `-1` for `C0`/`C1`
   * control characters; the caller is expected to either drop them or render
   * a placeholder.
   */
  def codePointWidth(cp: Int): Int =
    if cp == 0 then 0
    else if cp < 32 || (cp >= 0x7f && cp < 0xa0) then -1
    else if cp < 0x300 then 1                   // Latin: below every zero-width and wide range
    else if cp >= 0x2500 && cp <= 0x259f then 1 // box drawing and blocks: common, and in no range
    else if inRanges(WidthTables.Zero, cp) then 0
    else if inRanges(WidthTables.Wide, cp) then 2
    else 1

  /**
   * Display width of a single Java `Char`, usable when the caller can
   * guarantee BMP-only input. Surrogate halves report width 1 because we
   * cannot resolve them in isolation.
   */
  def charWidth(ch: Char): Int =
    if ch.isSurrogate then 1
    else codePointWidth(ch.toInt)

  /**
   * Sum of [[codePointWidth]] across `s`, treating an emoji style sequence as
   * width 2, a tab as width 4, as it is drawn, and other control characters as
   * width 0 (they would otherwise drag the total negative). Use this for layout
   * calculations — cell counts, viewport sizing, scroll offsets.
   */
  def stringWidth(s: String): Int =
    var i     = 0
    var total = 0
    while i < s.length do
      val cp = s.codePointAt(i)
      total += cells(s, i)
      i += java.lang.Character.charCount(cp)
    total

  /**
   * `s` without its C0, DEL and C1 control characters, which a terminal would
   * act on instead of printing. Returns `s` itself when there are none.
   */
  private[tui] def stripControls(s: String): String =
    var i = 0
    while i < s.length && !Character.isISOControl(s.charAt(i)) do i += 1
    if i == s.length then s else s.filterNot(Character.isISOControl(_))

  /** Cells of a tab: always the same number, wherever the row is cut or scrolled. */
  private val TabCells = 4

  /** `s` with each tab as four spaces, as it is drawn. */
  private[tui] def expandTabs(s: String): String = s.replace("\t", " " * TabCells)

  /**
   * [[codePointWidth]] of the code point at index `i` of `s`, or 2 if U+FE0F after
   * it asks for its emoji form. The U+FE0F itself has width 0.
   */
  private[tui] def widthAt(s: String, i: Int): Int =
    val cp   = s.codePointAt(i)
    val next = i + java.lang.Character.charCount(cp)
    if next < s.length && s.charAt(next) == EmojiStyle && inRanges(WidthTables.EmojiStyle, cp) then 2
    else codePointWidth(cp)

  /** Variation selector 16, which asks for the emoji form of the character before it. */
  private val EmojiStyle = '\ufe0f'

  /** Cells the code point at index `i` of `s` takes when drawn. */
  private def cells(s: String, i: Int): Int =
    if s.charAt(i) == '\t' then TabCells else math.max(0, widthAt(s, i))

  /**
   * Longest prefix of `s` whose display width is at most `maxCells`, never
   * splitting a wide glyph or surrogate pair. A tab counts as 4 cells; zero-width
   * and other control characters are kept and count as 0. Empty when `maxCells <= 0`.
   */
  def clipToCells(s: String, maxCells: Int): String =
    if maxCells <= 0 then ""
    else
      var w = 0
      var i = 0
      while i < s.length do
        val cp = s.codePointAt(i)
        w += cells(s, i)
        if w > maxCells then return s.substring(0, i)
        i += java.lang.Character.charCount(cp)
      s

  /**
   * [[clipToCells]], then right-pad with spaces to exactly `cells` display
   * cells. Empty when `cells <= 0`.
   */
  def fitToCells(s: String, cells: Int): String =
    val clipped = clipToCells(s, cells)
    clipped + " " * (cells - stringWidth(clipped))

  /**
   * Smallest UTF-16 index `i` such that `stringWidth(s.take(i))` is at least
   * `targetCells`, always on a code-point boundary and never between a
   * character and its U+FE0F; `s.length` if `s` is narrower than that.
   * Translates a scroll column back to a string index.
   */
  def charIndexAtCell(s: String, targetCells: Int): Int =
    var w = 0
    var i = 0
    while i < s.length && w < targetCells do
      val cp = s.codePointAt(i)
      w += cells(s, i)
      i += java.lang.Character.charCount(cp)
    if i > 0 && i < s.length && s.charAt(i) == EmojiStyle then i + 1 else i

  /** First index at or after `from` that does not hold a zero-width code point. */
  private[tui] def skipZeroWidth(s: String, from: Int): Int =
    var i = from
    while i < s.length && codePointWidth(s.codePointAt(i)) == 0 do i += Character.charCount(s.codePointAt(i))
    i

  /** Whether `cp` is inside one of `ranges`, a table of [[WidthTables]]. */
  private def inRanges(ranges: Array[Int], cp: Int): Boolean =
    val i = java.util.Arrays.binarySearch(ranges, cp)
    // Not found gives -(insertion point) - 1, and the insertion point is odd inside a range.
    i >= 0 || (i & 1) == 0

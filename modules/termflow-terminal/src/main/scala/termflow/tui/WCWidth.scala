package termflow.tui

/**
 * Display-width calculator for Unicode code points and strings, mirroring
 * the venerable `wcwidth` API by Markus Kuhn.
 *
 * Returns the number of terminal cells a code point occupies:
 *   - `-1` for control characters (the caller decides what to do)
 *   - `0`  for combining marks, zero-width joiners, and other composition glue
 *   - `1`  for the common case of narrow / latin / typical text
 *   - `2`  for East Asian Wide / Fullwidth characters and emoji that round
 *          to two cells in monospace
 *
 * Supplementary-plane code points beyond `0xFFFF` (most emoji, including ZWJ
 * sequences) are still handled at the [[stringWidth]] level — the
 * `String.codePoints` view yields full 32-bit code points — but they cannot
 * round-trip through a single Java `Char`. The cell grid stores them as
 * surrogate pairs in two adjacent cells; rendering quality on those is
 * terminal-dependent.
 *
 * Ambiguous-width characters (UAX #11 category A) default to width 1
 * ("narrow"). The convention matches xterm in the locale we target most
 * often; CJK locales that prefer width-2 rendering would need a
 * locale-aware override that is currently out of scope.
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
    else if cp < 0x300 then 1 // Latin: below every zero-width and wide range
    else if isZeroWidth(cp) then 0
    else if isWide(cp) then 2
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
   * Sum of [[codePointWidth]] across `s`, treating a tab as width 4, as it
   * is drawn, and other control characters as width 0 (they would otherwise
   * drag the total negative). Use this for layout calculations — cell
   * counts, viewport sizing, scroll offsets.
   */
  def stringWidth(s: String): Int =
    var i     = 0
    var total = 0
    while i < s.length do
      val cp = s.codePointAt(i)
      total += cells(cp)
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

  /** Cells `cp` takes when drawn. */
  private def cells(cp: Int): Int =
    if cp == '\t' then TabCells else math.max(0, codePointWidth(cp))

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
        w += cells(cp)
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
   * `targetCells`, always on a code-point boundary; `s.length` if `s` is
   * narrower than that. Translates a scroll column back to a string index.
   */
  def charIndexAtCell(s: String, targetCells: Int): Int =
    var w = 0
    var i = 0
    while i < s.length && w < targetCells do
      val cp = s.codePointAt(i)
      w += cells(cp)
      i += java.lang.Character.charCount(cp)
    i

  /**
   * Combining marks, zero-width joiner / non-joiner, and the variation
   * selectors. Sourced from Unicode general categories `Mn`, `Me`, `Cf` plus
   * the well-known explicit zero-width code points; not exhaustive but
   * covers the cases that matter for typical TUI content.
   */
  private def isZeroWidth(cp: Int): Boolean =
    cp == 0x200b ||                     // zero-width space
      cp == 0x200c ||                   // zero-width non-joiner
      cp == 0x200d ||                   // zero-width joiner
      cp == 0xfeff ||                   // BOM
      (cp >= 0x0300 && cp <= 0x036f) || // combining diacritical marks
      (cp >= 0x1ab0 && cp <= 0x1aff) || // combining marks ext.
      (cp >= 0x1dc0 && cp <= 0x1dff) || // combining marks supplement
      (cp >= 0x20d0 && cp <= 0x20ff) || // combining marks for symbols
      (cp >= 0xfe00 && cp <= 0xfe0f) || // variation selectors 1..16
      (cp >= 0xfe20 && cp <= 0xfe2f) || // combining half marks
      (cp >= 0xe0100 && cp <= 0xe01ef)  // variation selectors supp.

  /**
   * East Asian Wide / Fullwidth ranges plus the major emoji blocks. Derived
   * from Unicode UAX #11 (EastAsianWidth) — `W` and `F` rows — and a small
   * curated set of emoji ranges. Wide symbols and emoji are complete as of
   * Unicode 18.0.0. Updates with newer Unicode revisions are
   * cheap (just append a range).
   */
  private def isWide(cp: Int): Boolean =
    // CJK Symbols and Punctuation .. CJK Unified Ideographs Extension A
    (cp >= 0x1100 && cp <= 0x115f) || // Hangul Jamo
      // Symbols with default emoji presentation, and other wide symbols
      (cp >= 0x231a && cp <= 0x231b) || // watch, hourglass
      (cp >= 0x2329 && cp <= 0x232a) || // angle brackets
      (cp >= 0x23e9 && cp <= 0x23ec) || // fast-forward .. fast down
      cp == 0x23f0 ||                   // alarm clock
      cp == 0x23f3 ||                   // hourglass with flowing sand
      (cp >= 0x25fd && cp <= 0x25fe) || // medium small squares
      (cp >= 0x2614 && cp <= 0x2615) || // umbrella with rain, hot beverage
      (cp >= 0x2630 && cp <= 0x2637) || // trigrams
      (cp >= 0x2648 && cp <= 0x2653) || // zodiac signs
      cp == 0x267f ||                   // wheelchair
      (cp >= 0x268a && cp <= 0x268f) || // monograms, digrams
      cp == 0x2693 ||                   // anchor
      cp == 0x26a1 ||                   // high voltage
      (cp >= 0x26aa && cp <= 0x26ab) || // medium circles
      (cp >= 0x26bd && cp <= 0x26be) || // soccer ball, baseball
      (cp >= 0x26c4 && cp <= 0x26c5) || // snowman, sun behind cloud
      cp == 0x26ce ||                   // Ophiuchus
      cp == 0x26d4 ||                   // no entry
      cp == 0x26ea ||                   // church
      (cp >= 0x26f2 && cp <= 0x26f3) || // fountain, golf flag
      cp == 0x26f5 ||                   // sailboat
      cp == 0x26fa ||                   // tent
      cp == 0x26fd ||                   // fuel pump
      cp == 0x2705 ||                   // white heavy check mark
      (cp >= 0x270a && cp <= 0x270b) || // raised fist, raised hand
      cp == 0x2728 ||                   // sparkles
      cp == 0x274c ||                   // cross mark
      cp == 0x274e ||                   // squared cross mark
      (cp >= 0x2753 && cp <= 0x2755) || // question and exclamation ornaments
      cp == 0x2757 ||                   // heavy exclamation mark
      (cp >= 0x2795 && cp <= 0x2797) || // heavy plus, minus, division
      cp == 0x27b0 ||                   // curly loop
      cp == 0x27bf ||                   // double curly loop
      (cp >= 0x2b1b && cp <= 0x2b1c) || // large squares
      cp == 0x2b50 ||                   // star
      cp == 0x2b55 ||                   // heavy large circle
      (cp >= 0x2e80 && cp <= 0x303e) || // CJK Radicals Supplement, Kangxi
      (cp >= 0x3041 && cp <= 0x33ff) || // Hiragana, Katakana, CJK Sym/Punc
      (cp >= 0x3400 && cp <= 0x4dbf) || // CJK Unified Ideographs Ext A
      (cp >= 0x4dc0 && cp <= 0x4dff) || // Yijing Hexagram Symbols
      (cp >= 0x4e00 && cp <= 0x9fff) || // CJK Unified Ideographs
      (cp >= 0xa000 && cp <= 0xa4cf) || // Yi Syllables
      (cp >= 0xac00 && cp <= 0xd7a3) || // Hangul Syllables
      (cp >= 0xf900 && cp <= 0xfaff) || // CJK Compatibility Ideographs
      (cp >= 0xfe10 && cp <= 0xfe19) || // Vertical Forms
      (cp >= 0xfe30 && cp <= 0xfe4f) || // CJK Compatibility Forms
      (cp >= 0xfe50 && cp <= 0xfe52) || // Small Form Variants
      (cp >= 0xfe54 && cp <= 0xfe66) || // Small Form Variants
      (cp >= 0xfe68 && cp <= 0xfe6b) || // Small Form Variants
      (cp >= 0xff00 && cp <= 0xff60) || // Fullwidth Forms
      (cp >= 0xffe0 && cp <= 0xffe6) || // Fullwidth signs
      // Emoji / pictographs
      (cp >= 0x1d300 && cp <= 0x1d356) || // Tai Xuan Jing Symbols
      (cp >= 0x1d360 && cp <= 0x1d376) || // Counting Rod Numerals
      cp == 0x1f004 ||                    // mahjong red dragon
      cp == 0x1f0cf ||                    // joker
      cp == 0x1f18e ||                    // squared AB
      (cp >= 0x1f191 && cp <= 0x1f19a) || // squared CL .. squared VS
      cp == 0x1f1ae ||                    // Tomobiki symbol
      (cp >= 0x1f200 && cp <= 0x1f202) || // Enclosed Ideographic Supplement
      (cp >= 0x1f210 && cp <= 0x1f23b) || // Enclosed Ideographic Supplement
      (cp >= 0x1f240 && cp <= 0x1f248) || // Enclosed Ideographic Supplement
      (cp >= 0x1f250 && cp <= 0x1f251) || // Enclosed Ideographic Supplement
      (cp >= 0x1f260 && cp <= 0x1f265) || // Enclosed Ideographic Supplement
      (cp >= 0x1f300 && cp <= 0x1f64f) || // Misc Symbols, Emoticons
      (cp >= 0x1f680 && cp <= 0x1f6ff) || // Transport & Map
      (cp >= 0x1f700 && cp <= 0x1f77f) || // Alchemical
      cp == 0x1f7da ||                    // black circle with white bar
      (cp >= 0x1f7e0 && cp <= 0x1f7eb) || // large coloured circles and squares
      cp == 0x1f7f0 ||                    // heavy equals sign
      (cp >= 0x1f900 && cp <= 0x1f9ff) || // Supplemental Symbols and Pictographs
      (cp >= 0x1fa70 && cp <= 0x1faff) || // Symbols and Pictographs Ext-A
      (cp >= 0x20000 && cp <= 0x2fffd) || // CJK Ideographs Extension B..F
      (cp >= 0x30000 && cp <= 0x3fffd)    // CJK Ideographs Extension G+

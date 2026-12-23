package termflow.tui

import org.scalatest.funsuite.AnyFunSuite

class WCWidthSpec extends AnyFunSuite:

  test("ASCII printable code points are width 1") {
    assert(WCWidth.codePointWidth('A') == 1)
    assert(WCWidth.codePointWidth(' ') == 1)
    assert(WCWidth.codePointWidth('~') == 1)
  }

  test("control characters report -1") {
    assert(WCWidth.codePointWidth(0x07) == -1) // BEL
    assert(WCWidth.codePointWidth(0x1b) == -1) // ESC
    assert(WCWidth.codePointWidth(0x7f) == -1) // DEL
  }

  test("CJK characters are width 2") {
    assert(WCWidth.codePointWidth('中') == 2) // U+4E2D
    assert(WCWidth.codePointWidth('日') == 2)
    assert(WCWidth.codePointWidth('한') == 2)    // Hangul syllable
    assert(WCWidth.codePointWidth(0x3042) == 2) // ぁ Hiragana
  }

  test("Fullwidth ASCII variants are width 2") {
    assert(WCWidth.codePointWidth(0xff21) == 2) // Ａ fullwidth A
    assert(WCWidth.codePointWidth(0xff10) == 2) // ０ fullwidth 0
  }

  test("emoji code points are width 2") {
    assert(WCWidth.codePointWidth(0x1f600) == 2) // 😀
    assert(WCWidth.codePointWidth(0x1f389) == 2) // 🎉
    assert(WCWidth.codePointWidth(0x1f680) == 2) // 🚀
  }

  test("symbols and emoji that are wide in EastAsianWidth.txt are width 2") {
    List("✅", "❌", "⚡", "⭐", "⌛", "🟠").foreach(s => assert(WCWidth.stringWidth(s) == 2, s))

    // First and last code point of each range; the code points around it are not wide.
    val ranges = List(
      0x231a  -> 0x231b,
      0x2329  -> 0x232a,
      0x23e9  -> 0x23ec,
      0x23f0  -> 0x23f0,
      0x23f3  -> 0x23f3,
      0x25fd  -> 0x25fe,
      0x2614  -> 0x2615,
      0x2630  -> 0x2637,
      0x2648  -> 0x2653,
      0x267f  -> 0x267f,
      0x268a  -> 0x268f,
      0x2693  -> 0x2693,
      0x26a1  -> 0x26a1,
      0x26aa  -> 0x26ab,
      0x26bd  -> 0x26be,
      0x26c4  -> 0x26c5,
      0x26ce  -> 0x26ce,
      0x26d4  -> 0x26d4,
      0x26ea  -> 0x26ea,
      0x26f2  -> 0x26f3,
      0x26f5  -> 0x26f5,
      0x26fa  -> 0x26fa,
      0x26fd  -> 0x26fd,
      0x2705  -> 0x2705,
      0x270a  -> 0x270b,
      0x2728  -> 0x2728,
      0x274c  -> 0x274c,
      0x274e  -> 0x274e,
      0x2753  -> 0x2755,
      0x2757  -> 0x2757,
      0x2795  -> 0x2797,
      0x27b0  -> 0x27b0,
      0x27bf  -> 0x27bf,
      0x2b1b  -> 0x2b1c,
      0x2b50  -> 0x2b50,
      0x2b55  -> 0x2b55,
      0xfe10  -> 0xfe19,
      0xfe54  -> 0xfe66,
      0xfe68  -> 0xfe6b,
      0x1d300 -> 0x1d356,
      0x1d360 -> 0x1d376,
      0x1f004 -> 0x1f004,
      0x1f0cf -> 0x1f0cf,
      0x1f18e -> 0x1f18e,
      0x1f191 -> 0x1f19a,
      0x1f1ae -> 0x1f1ae,
      0x1f200 -> 0x1f202,
      0x1f210 -> 0x1f23b,
      0x1f240 -> 0x1f248,
      0x1f250 -> 0x1f251,
      0x1f260 -> 0x1f265,
      0x1f7da -> 0x1f7da,
      0x1f7e0 -> 0x1f7eb,
      0x1f7f0 -> 0x1f7f0
    )
    ranges.foreach { (first, last) =>
      assert(WCWidth.codePointWidth(first) == 2, first.toHexString)
      assert(WCWidth.codePointWidth(last) == 2, last.toHexString)
      assert(WCWidth.codePointWidth(first - 1) != 2, (first - 1).toHexString)
      assert(WCWidth.codePointWidth(last + 1) != 2, (last + 1).toHexString)
    }
    // These touch another wide range.
    List(0x4dc0, 0x4dff, 0xfe50, 0xfe52).foreach(cp => assert(WCWidth.codePointWidth(cp) == 2, cp.toHexString))
    assert(WCWidth.codePointWidth(0xfe53) == 1)
  }

  test("narrow symbols drawn by the widgets stay width 1") {
    val symbols = "▲▼▶◀●○◉✓✗☐☑★☆·…←↑→↓↳◐◓◑◒"
    val blocks  = (0x2500 to 0x259f) ++ (0x2800 to 0x28ff) // box drawing, block elements, braille
    (symbols.map(_.toInt) ++ blocks).foreach(cp => assert(WCWidth.codePointWidth(cp) == 1, cp.toHexString))
  }

  test("combining marks and ZWJ are width 0") {
    assert(WCWidth.codePointWidth(0x0301) == 0) // combining acute accent
    assert(WCWidth.codePointWidth(0x200d) == 0) // ZWJ
    assert(WCWidth.codePointWidth(0xfe0f) == 0) // VS16 (emoji presentation)
    assert(WCWidth.codePointWidth(0x200b) == 0) // zero-width space
  }

  test("marks, format characters and joining Hangul are width 0, with exact range ends") {
    val ranges = List(
      0x0483  -> 0x0489,  // Cyrillic, with enclosing marks
      0x0591  -> 0x05bd,  // Hebrew points
      0x05c1  -> 0x05c2,  // shin and sin dot
      0x0610  -> 0x061a,  // Arabic signs
      0x064b  -> 0x065f,  // Arabic vowels
      0x093c  -> 0x093c,  // Devanagari nukta
      0x094d  -> 0x094d,  // Devanagari virama
      0x0e34  -> 0x0e3a,  // Thai vowels
      0x0e47  -> 0x0e4e,  // Thai tone marks
      0x1160  -> 0x11ff,  // Hangul vowels and final consonants
      0x200b  -> 0x200f,  // zero-width characters and direction marks
      0x202a  -> 0x202e,  // direction controls
      0x302a  -> 0x302d,  // tone marks in a wide block
      0x3099  -> 0x309a,  // kana voicing marks in a wide block
      0xd7b0  -> 0xd7c6,  // Hangul Jamo Extended-B, which has a gap
      0xd7cb  -> 0xd7fb,
      0xe0020 -> 0xe007f, // tags
      0xe0100 -> 0xe01ef  // variation selectors
    )
    ranges.foreach { (first, last) =>
      assert(WCWidth.codePointWidth(first) == 0, first.toHexString)
      assert(WCWidth.codePointWidth(last) == 0, last.toHexString)
      assert(WCWidth.codePointWidth(first - 1) > 0, (first - 1).toHexString)
      assert(WCWidth.codePointWidth(last + 1) > 0, (last + 1).toHexString)
    }
  }

  test("spacing marks, the soft hyphen and visible format characters are width 1") {
    val spacingMarks = List(0x0903, 0x093e, 0x093f, 0x0940)
    val arabicSigns  = (0x0600 to 0x0605) ++ List(0x06dd, 0x070f, 0x0890, 0x0891, 0x08e2, 0x110bd, 0x110cd)
    (0xad :: spacingMarks ++ arabicSigns).foreach(cp => assert(WCWidth.codePointWidth(cp) == 1, cp.toHexString))
  }

  test("unassigned code points are wide only where Unicode reserves them for ideographs") {
    List(0xfa6e, 0x2a6e0, 0x2fffd, 0x3fffd).foreach(cp => assert(WCWidth.codePointWidth(cp) == 2, cp.toHexString))
    List(0x0378, 0x2e9a, 0x2fffe, 0x3fffe, 0x10ffff).foreach(cp =>
      assert(WCWidth.codePointWidth(cp) == 1, cp.toHexString)
    )
  }

  test("ambiguous-width characters and text-style pictographs are width 1") {
    // ± § → ① ㉈ and, without a variation selector, the desktop computer
    List(0xb1, 0xa7, 0x2192, 0x2460, 0x3248, 0x1f5a5).foreach(cp =>
      assert(WCWidth.codePointWidth(cp) == 1, cp.toHexString)
    )
  }

  test("the width tables are ordered, separate and clear of the early exits") {
    def ranges(table: Array[Int]) = table.toList.grouped(2).map(r => (r.head, r.last)).toList
    List(WidthTables.Wide, WidthTables.Zero).foreach { table =>
      assert(table.length % 2 == 0)
      ranges(table).foreach((first, last) => assert(first <= last, first.toHexString))
      ranges(table).zip(ranges(table).drop(1)).foreach { case ((_, last), (next, _)) =>
        assert(last + 1 < next, next.toHexString)
      }
    }
    val emoji = ranges(WidthTables.EmojiStyle)
    assert(emoji == emoji.sorted && emoji.forall((first, last) => first <= last))
    emoji.foreach((first, last) => (first to last).foreach(cp => assert(WCWidth.codePointWidth(cp) == 1)))
    val all = (ranges(WidthTables.Wide) ++ ranges(WidthTables.Zero) :+ (0x2500, 0x259f)).sorted
    assert(all.head._1 >= 0x300)
    all.zip(all.drop(1)).foreach { case ((_, last), (next, _)) => assert(last < next, next.toHexString) }
  }

  private val desktop = "\ud83d\udda5\ufe0f" // 🖥️: 3 chars, 2 cells
  private val warning = "\u26a0\ufe0f"       // ⚠️: 2 chars, 2 cells

  test("a symbol followed by U+FE0F is two cells in a string, and alone keeps its own width") {
    List(desktop, warning, "\u2764\ufe0f", "1\ufe0f\u20e3", "#\ufe0f", "\u00a9\ufe0f").foreach { s =>
      assert(WCWidth.stringWidth(s) == 2, s)
      assert(WCWidth.stringWidth("a" + s + "b") == 4, s)
      assert(WCWidth.stringWidth(s.takeWhile(_ != '\ufe0f')) == 1, s)
    }
    assert(WCWidth.stringWidth("✅\ufe0f") == 2)      // already wide
    assert(WCWidth.stringWidth("a\ufe0f") == 1)      // no emoji form
    assert(WCWidth.stringWidth("\u26a0\ufe0e") == 1) // U+FE0E asks for the text form
    assert(WCWidth.stringWidth("\ufe0f") == 0)
    assert(WCWidth.stringWidth("e\u0301\ufe0f") == 1) // not directly after the base
  }

  test("clipping and cell lookup keep a symbol and its U+FE0F together") {
    List(desktop, warning).foreach { s =>
      assert(WCWidth.clipToCells("a" + s + "b", 2) == "a", "one cell is not enough for the symbol")
      assert(WCWidth.clipToCells("a" + s + "b", 3) == "a" + s)
      assert(WCWidth.fitToCells("a" + s, 2) == "a ")
      List(1, 2).foreach(n => assert(WCWidth.charIndexAtCell(s + "b", n) == s.length))
      assert(WCWidth.charIndexAtCell(s + "b", 3) == s.length + 1)
    }
  }

  test("stringWidth of text with marks counts the letters") {
    assert(WCWidth.stringWidth("\u05e9\u05b8\u05c1\u05dc\u05d5\u05b9\u05dd") == 4)       // Hebrew shalom
    assert(WCWidth.stringWidth("\u0645\u064f\u062d\u064e\u0645\u0651\u064e\u062f") == 4) // Arabic Muhammad
    assert(WCWidth.stringWidth("\u0e17\u0e35\u0e48\u0e19\u0e35\u0e48") == 2)             // Thai "here"
    assert(WCWidth.stringWidth("\u0939\u093f\u0928\u094d\u0926\u0940") == 5) // Hindi: 3 letters, 2 spacing vowels
    assert(WCWidth.stringWidth("\u1112\u1161\u11ab") == 2)                   // one Hangul syllable from three jamo
  }

  test("stringWidth sums code-point widths and ignores controls") {
    assert(WCWidth.stringWidth("hello") == 5)
    assert(WCWidth.stringWidth("中国") == 4)
    assert(WCWidth.stringWidth("a中b") == 4)          // 1 + 2 + 1
    assert(WCWidth.stringWidth("helloworld") == 10) // ESC swallowed
    assert(WCWidth.stringWidth("é") == 1)           // e + combining acute
    assert(WCWidth.stringWidth("") == 0)
  }

  test("stringWidth handles surrogate-pair emoji") {
    val rocket = new String(Character.toChars(0x1f680))
    assert(rocket.length == 2)               // two Java chars
    assert(WCWidth.stringWidth(rocket) == 2) // one wide column pair
  }

  test("the NUL code point reports width 0 (no rendering)") {
    assert(WCWidth.codePointWidth(0) == 0)
  }

  test("charWidth treats surrogate halves as width 1") {
    val rocket = Character.toChars(0x1f680)
    // High and low surrogates of U+1F680. In isolation each reports 1
    // because the renderer cannot resolve the supplementary code point
    // from a single Char.
    assert(WCWidth.charWidth(rocket(0)) == 1)
    assert(WCWidth.charWidth(rocket(1)) == 1)
  }

  test("charWidth on a BMP character delegates to codePointWidth") {
    assert(WCWidth.charWidth('A') == 1)
    assert(WCWidth.charWidth('中') == 2)
    assert(WCWidth.charWidth(0x07.toChar) == -1)
    assert(WCWidth.charWidth(0x0301.toChar) == 0) // combining acute
  }

  private val rocket = new String(Character.toChars(0x1f680)) // 2 chars, 2 cells
  private val eAcute = "e\u0301"                              // 2 chars, 1 cell

  test("clipToCells keeps the longest prefix that fits, never splitting a glyph") {
    assert(WCWidth.clipToCells("hello", 3) == "hel")
    assert(WCWidth.clipToCells("hi", 5) == "hi")
    assert(WCWidth.clipToCells("a中b", 2) == "a") // 中 would straddle the edge
    assert(WCWidth.clipToCells("a中b", 3) == "a中")
    assert(WCWidth.clipToCells("a" + rocket, 2) == "a")
    assert(WCWidth.clipToCells("a" + rocket, 3) == "a" + rocket)
  }

  test("clipToCells keeps zero-width and control characters at the edge") {
    assert(WCWidth.clipToCells(eAcute + "x", 1) == eAcute)
    assert(WCWidth.clipToCells("a\u0007b", 1) == "a\u0007")
  }

  test("fitToCells clips or right-pads to the exact cell width") {
    assert(WCWidth.fitToCells("hello", 3) == "hel")
    assert(WCWidth.fitToCells("hi", 4) == "hi  ")
    assert(WCWidth.fitToCells("a中b", 2) == "a ") // pads the half-cell gap
    assert(WCWidth.fitToCells(rocket, 3) == rocket + " ")
    assert(WCWidth.fitToCells(eAcute, 2) == eAcute + " ")
  }

  test("charIndexAtCell returns a code-point boundary at or past the target") {
    assert(WCWidth.charIndexAtCell("hello", 3) == 3)
    assert(WCWidth.charIndexAtCell("hi", 5) == 2)
    assert(WCWidth.charIndexAtCell("a中b", 2) == 2) // lands after 中, not inside
    assert(WCWidth.charIndexAtCell(rocket + "x", 1) == 2)
    assert(WCWidth.charIndexAtCell(eAcute + "x", 2) == 3)
  }

  test("cell helpers treat zero and negative widths as empty") {
    List(0, -1).foreach { n =>
      assert(WCWidth.clipToCells("\u0301a", n) == "")
      assert(WCWidth.fitToCells("\u0301a", n) == "")
      assert(WCWidth.charIndexAtCell("\u0301a", n) == 0)
    }
  }

  test("a tab measures and clips as four cells") {
    assert(WCWidth.stringWidth("a\tb") == 6)
    assert(WCWidth.clipToCells("a\tb", 4) == "a")
    assert(WCWidth.clipToCells("a\tb", 5) == "a\t")
    assert(WCWidth.fitToCells("a\tb", 4) == "a   ")
    assert(WCWidth.charIndexAtCell("a\tb", 2) == 2)
    assert(WCWidth.charIndexAtCell("a\tb", 6) == 3)
  }

  test("stripControls removes C0, DEL and C1 and keeps everything else") {
    val controls = ((0x00 to 0x1f) ++ (0x7f to 0x9f)).map(_.toChar).mkString
    val kept     = " ~\u00a0" + eAcute + "\u200d\ufe0f中" + rocket
    assert(WCWidth.stripControls(controls + kept + controls) == kept)
    assert(WCWidth.stripControls(kept) eq kept)
  }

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

  test("combining marks and ZWJ are width 0") {
    assert(WCWidth.codePointWidth(0x0301) == 0) // combining acute accent
    assert(WCWidth.codePointWidth(0x200d) == 0) // ZWJ
    assert(WCWidth.codePointWidth(0xfe0f) == 0) // VS16 (emoji presentation)
    assert(WCWidth.codePointWidth(0x200b) == 0) // zero-width space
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

  test("stripControls removes C0, DEL and C1 and keeps everything else") {
    val controls = ((0x00 to 0x1f) ++ (0x7f to 0x9f)).map(_.toChar).mkString
    val kept     = " ~\u00a0" + eAcute + "\u200d\ufe0f中" + rocket
    assert(WCWidth.stripControls(controls + kept + controls) == kept)
    assert(WCWidth.stripControls(kept) eq kept)
  }

package termflow.tui.widgets

import org.scalatest.funsuite.AnyFunSuite
import termflow.tui.*
import termflow.tui.KeyDecoder.InputKey

class MultiLineInputSpec extends AnyFunSuite:

  given Theme = Theme.dark

  // ---- State.of -----------------------------------------------------------

  test("State.of seeds empty editor with one empty line"):
    val s = MultiLineInput.State.of("")
    assert(s.lines == Vector(""))
    assert(s.cursorRow == 0 && s.cursorCol == 0)

  test("State.of splits text on newlines and parks cursor at the end"):
    val s = MultiLineInput.State.of("a\nbb\nccc")
    assert(s.lines == Vector("a", "bb", "ccc"))
    assert(s.cursorRow == 2)
    assert(s.cursorCol == 3)

  test("State.of splits on \\r\\n and \\r as well as \\n"):
    val s = MultiLineInput.State.of("a\r\nbb\rccc\r\n")
    assert(s.lines == Vector("a", "bb", "ccc", ""))
    assert(s.cursorRow == 3 && s.cursorCol == 0)

  // ---- CharKey ------------------------------------------------------------

  test("CharKey inserts at the cursor and advances col"):
    val (s, _) = MultiLineInput.handleKey[String](MultiLineInput.State.empty, InputKey.CharKey('a'))
    assert(s.lines == Vector("a"))
    assert(s.cursorCol == 1)

  // ---- Enter --------------------------------------------------------------

  test("Enter splits the current line at the cursor"):
    val initial = MultiLineInput.State.of("hello").copy(cursorCol = 2)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Enter)
    assert(s.lines == Vector("he", "llo"))
    assert(s.cursorRow == 1 && s.cursorCol == 0)

  // ---- Backspace ----------------------------------------------------------

  test("Backspace at start of a line joins with the previous line"):
    val initial = MultiLineInput.State(lines = Vector("foo", "bar"), cursorRow = 1, cursorCol = 0)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Backspace)
    assert(s.lines == Vector("foobar"))
    assert(s.cursorRow == 0 && s.cursorCol == 3)

  test("Backspace inside a line deletes a grapheme"):
    val initial = MultiLineInput.State.of("a\uD83D\uDE00b").copy(cursorCol = 3) // after the emoji
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Backspace)
    assert(s.lines == Vector("ab"))
    assert(s.cursorCol == 1)

  // ---- Delete -------------------------------------------------------------

  test("Delete at end of a line joins with the following line"):
    val initial = MultiLineInput.State(lines = Vector("foo", "bar"), cursorRow = 0, cursorCol = 3)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Delete)
    assert(s.lines == Vector("foobar"))
    assert(s.cursorRow == 0 && s.cursorCol == 3)

  // ---- Arrows -------------------------------------------------------------

  test("ArrowUp/ArrowDown moves the cursor between rows, clamping col"):
    val initial = MultiLineInput.State(lines = Vector("ab", "longer"), cursorRow = 1, cursorCol = 5)
    val (up, _) = MultiLineInput.handleKey[String](initial, InputKey.ArrowUp)
    assert(up.cursorRow == 0)
    assert(up.cursorCol == 2, "col clamps to the shorter row")
    val (down, _) = MultiLineInput.handleKey[String](up, InputKey.ArrowDown)
    assert(down.cursorRow == 1)
    // Clamping doesn't restore the original column.
    assert(down.cursorCol == 2)

  test("ArrowUp/ArrowDown keep the display column across tabs and wide characters, on a grapheme boundary"):
    val family = "\ud83d\udc68\u200d\ud83d\udc69\u200d\ud83d\udc67"
    List(
      ("\tab", 2, "abcdefgh", 5), // cell 5
      ("abcdefgh", 5, "\tab", 2),
      ("abcdefgh", 3, "\tab", 0), // inside the tab
      ("abcd", 2, "中文x", 1),
      ("abcd", 3, "中文x", 1), // second half of 文
      ("中文x", 2, "abcdefgh", 4),
      ("abc", 1, "\ud83d\ude00\ud83d\ude00", 0),
      ("abc", 2, "\ud83d\ude00\ud83d\ude00", 2),
      ("abc", 2, "xe\u0301y", 3),
      ("abc", 3, family + "x", 0),
      ("abcd", 4, "中", 1) // past the end
    ).foreach { (from, col, to, expected) =>
      val down = MultiLineInput.State(lines = Vector(from, to), cursorRow = 0, cursorCol = col)
      val up   = MultiLineInput.State(lines = Vector(to, from), cursorRow = 1, cursorCol = col)
      assert(
        MultiLineInput.handleKey[String](down, InputKey.ArrowDown)._1 == down.copy(cursorRow = 1, cursorCol = expected)
      )
      assert(MultiLineInput.handleKey[String](up, InputKey.ArrowUp)._1 == up.copy(cursorRow = 0, cursorCol = expected))
    }

  test("ArrowLeft at start of a line moves to the end of the previous line"):
    val initial = MultiLineInput.State(lines = Vector("ab", "cd"), cursorRow = 1, cursorCol = 0)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.ArrowLeft)
    assert(s.cursorRow == 0 && s.cursorCol == 2)

  test("ArrowRight at end of a line moves to start of the next line"):
    val initial = MultiLineInput.State(lines = Vector("ab", "cd"), cursorRow = 0, cursorCol = 2)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.ArrowRight)
    assert(s.cursorRow == 1 && s.cursorCol == 0)

  test("ArrowLeft steps over a surrogate pair"):
    val initial = MultiLineInput.State.of("a\uD83D\uDE00b").copy(cursorCol = 3)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.ArrowLeft)
    assert(s.cursorCol == 1, "should jump back over the surrogate pair")

  // ---- Tab ---------------------------------------------------------------

  test("Tab inserts a literal '\\t' into the cursor row"):
    val (s, _) = MultiLineInput.handleKey[String](MultiLineInput.State.empty, InputKey.Tab)
    assert(s.lines == Vector("\t"))
    assert(s.cursorCol == 1)

  // ---- Home / End ---------------------------------------------------------

  test("Home moves to col 0; End moves to end of line"):
    val initial = MultiLineInput.State.of("hello").copy(cursorCol = 2)
    val (h, _)  = MultiLineInput.handleKey[String](initial, InputKey.Home)
    val (e, _)  = MultiLineInput.handleKey[String](initial, InputKey.End)
    assert(h.cursorCol == 0)
    assert(e.cursorCol == 5)

  // ---- Paste --------------------------------------------------------------

  test("Paste empty text is a no-op"):
    val initial = MultiLineInput.State.of("hello")
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Paste(""))
    assert(s == initial)

  test("Paste single line inserts at cursor"):
    val initial = MultiLineInput.State.of("hello").copy(cursorCol = 2)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Paste("XY"))
    assert(s.lines == Vector("heXYllo"))
    assert(s.cursorCol == 4)

  test("Paste multiline splits at cursor across rows"):
    val initial = MultiLineInput.State.of("hello").copy(cursorCol = 2)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Paste("XY\nZ"))
    assert(s.lines == Vector("heXY", "Zllo"))
    assert(s.cursorRow == 1)
    assert(s.cursorCol == 1)

  test("Paste multiline at start of line prepends rows"):
    val initial = MultiLineInput.State(lines = Vector("foo", "bar"), cursorRow = 0, cursorCol = 0)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Paste("A\nB"))
    assert(s.lines == Vector("A", "Bfoo", "bar"))
    assert(s.cursorRow == 1)
    assert(s.cursorCol == 1)

  List(
    "\\r"          -> "XY\rmid\rZ",
    "\\r\\n"       -> "XY\r\nmid\r\nZ",
    "mixed breaks" -> "XY\r\nmid\rZ"
  ).foreach { case (name, pasted) =>
    test(s"Paste with $name in the middle of a line splits it across rows"):
      val initial = MultiLineInput.State.of("hello").copy(cursorCol = 2)
      val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Paste(pasted))
      assert(s.lines == Vector("heXY", "mid", "Zllo"))
      assert(s.cursorRow == 2 && s.cursorCol == 1)
  }

  test("Paste keeps empty lines, including after a trailing break"):
    val initial = MultiLineInput.State.of("hello").copy(cursorCol = 2)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Paste("X\n\r\r\n"))
    assert(s.lines == Vector("heX", "", "", "llo"))
    assert(s.cursorRow == 3 && s.cursorCol == 0)

  // ---- Supplementary -------------------------------------------------------

  test("Supplementary inserts surrogate pair at cursor"):
    val initial = MultiLineInput.State.of("hello").copy(cursorCol = 2)
    val (s, _)  = MultiLineInput.handleKey[String](initial, InputKey.Supplementary(0x1f600)) // 😀
    assert(s.lines == Vector("he😀llo"))
    assert(s.cursorCol == 4) // surrogate pair occupies 2 chars

  test("Supplementary survives round-trip"):
    // Insert 😀 (U+1F600), verify it comes back as the correct code point
    val (s1, _) = MultiLineInput.handleKey[String](MultiLineInput.State.empty, InputKey.Supplementary(0x1f600))
    assert(s1.text.codePointAt(0) == 0x1f600)
    // Insert 🚀 (U+1F680)
    val (s2, _) = MultiLineInput.handleKey[String](s1, InputKey.Supplementary(0x1f680))
    assert(s2.text == new String(Character.toChars(0x1f600)) + new String(Character.toChars(0x1f680)))

  // ---- Submit (new overload) ----------------------------------------------

  test("submit key returns the full text as a Cmd and resets editor"):
    val state = MultiLineInput.State(lines = Vector("hello", "world"))
    val (s, cmd) = MultiLineInput.handleKey[String](state, InputKey.Ctrl('J'), InputKey.Ctrl('J'))(text =>
      Right(s"submitted: $text")
    )
    assert(s == MultiLineInput.State.empty)
    assert(cmd.isDefined)
    cmd.foreach {
      case Cmd.GCmd(msg) => assert(msg == "submitted: hello\nworld")
      case other         => fail(s"expected GCmd, got $other")
    }

  test("submit key does nothing when editor is empty"):
    val state    = MultiLineInput.State.empty
    val (s, cmd) = MultiLineInput.handleKey[String](state, InputKey.Ctrl('J'), InputKey.Ctrl('J'))(text => Right(text))
    assert(s == MultiLineInput.State.empty)
    assert(cmd.isEmpty)

  test("submit key does nothing when editor is whitespace-only"):
    val state    = MultiLineInput.State(lines = Vector("   ", "\t"))
    val (s, cmd) = MultiLineInput.handleKey[String](state, InputKey.Ctrl('J'), InputKey.Ctrl('J'))(text => Right(text))
    assert(s == MultiLineInput.State.empty)
    assert(cmd.isEmpty)

  test("non-submit keys delegate to base editing"):
    val state = MultiLineInput.State(lines = Vector("hello"), cursorCol = 5)
    val (s, cmd) =
      MultiLineInput.handleKey[String](state, InputKey.CharKey('!'), InputKey.Ctrl('J'))(text => Right(text))
    assert(s.lines == Vector("hello!"))
    assert(s.cursorCol == 6)
    assert(cmd.isEmpty)

  test("submit surfaces Left as TermFlowErrorCmd"):
    val state = MultiLineInput.State(lines = Vector("bad"))
    val (s, cmd) = MultiLineInput.handleKey[String](state, InputKey.Ctrl('J'), InputKey.Ctrl('J'))(_ =>
      Left(TermFlowError.Validation("rejected"))
    )
    assert(s == MultiLineInput.State.empty)
    assert(cmd.isDefined)
    cmd.foreach {
      case Cmd.TermFlowErrorCmd(TermFlowError.Validation("rejected")) => succeed
      case other                                                      => fail(s"expected TermFlowErrorCmd, got $other")
    }

  test("base handleKey still returns None for all keys"):
    val state    = MultiLineInput.State.of("hello\nworld")
    val (s, cmd) = MultiLineInput.handleKey[String](state, InputKey.Enter)
    assert(s.lines.size == 3)
    assert(cmd.isEmpty)

  // ---- render -------------------------------------------------------------

  test("render emits one node per visible row"):
    val s     = MultiLineInput.State(lines = Vector("a", "b", "c"), cursorRow = 0, cursorCol = 0)
    val nodes = MultiLineInput.render(s, width = 10, height = 3)
    assert(nodes.size == 3)
    // Every visible row is a TextNode — the cursor row uses a
    // reverse-video cell rather than commandeering the hardware cursor.
    assert(nodes.forall(_.isInstanceOf[TextNode]))

  test("render scrolls so the cursor row stays visible"):
    val lines = (0 until 10).map(i => s"line-$i").toVector
    val s     = MultiLineInput.State(lines = lines, cursorRow = 9, cursorCol = 0)
    val nodes = MultiLineInput.render(s, width = 20, height = 3)
    assert(nodes.size == 3)
    // The cursor row (#9) is the last visible row. Concatenate text
    // segments to recover its rendered string.
    val texts = nodes.map { case t: TextNode => t.txt.map(_.txt).mkString; case _ => "" }
    assert(texts.last.startsWith("line-9"))

  test("cursor row is clipped to the viewport width and keeps the cursor visible"):
    // Regression: the cursor row emitted the whole line verbatim, so a line
    // longer than the viewport overflowed `width` cells. It must now render
    // exactly `width` cells with the cursor scrolled into view.
    val long  = "x" * 100
    val s     = MultiLineInput.State(lines = Vector(long), cursorRow = 0, cursorCol = 80)
    val nodes = MultiLineInput.render(s, width = 10, height = 1)
    assert(nodes.size == 1)
    val rowText = nodes.head.asInstanceOf[TextNode].txt.map(_.txt).mkString
    assert(WCWidth.stringWidth(rowText) == 10, s"row width ${WCWidth.stringWidth(rowText)} for [$rowText]")

  test("cursor on a control character is drawn as a space and the row stays exactly width cells"):
    for
      control <- List("\t", "\u0000", "\u001b", "\u0085")
      prefix  <- List("", "ab", "x" * 30)
      suffix  <- List("", "cd", "y" * 30)
    do
      val s = MultiLineInput.State(lines = Vector(prefix + control + suffix), cursorCol = prefix.length)
      MultiLineInput.render(s, width = 10, height = 1) match
        case List(TextNode(_, _, segments, _)) =>
          assert(segments(1) == Text(" ", summon[Theme].inverse))
          assert(WCWidth.stringWidth(segments.map(_.txt).mkString) == 10)
        case other => fail(s"expected one TextNode, got $other")

  private def rows(s: MultiLineInput.State, width: Int): List[String] =
    MultiLineInput.render(s, width, height = 5).map {
      case TextNode(_, _, segments, _) => segments.map(_.txt).mkString
      case other                       => fail(s"expected a TextNode, got $other")
    }

  /** Cell of the reverse-video cursor on the first row. */
  private def cursorCell(s: MultiLineInput.State, width: Int): Int =
    MultiLineInput.render(s, width, height = 5).head match
      case TextNode(_, _, before :: Text(" " | "a" | "b" | "c", style) :: _, _) if style == summon[Theme].inverse =>
        WCWidth.stringWidth(before.txt)
      case other => fail(s"expected a cursor row, got $other")

  test("a tab takes four cells wherever the cursor is, and stays a tab in the text"):
    val s = MultiLineInput.State(lines = Vector("a\tb", "c"))
    for (col, cell) <- List(0 -> 0, 1 -> 1, 2 -> 5, 3 -> 6) do
      val at = s.copy(cursorCol = col)
      assert(rows(at, 10).head == "a    b    ")
      assert(cursorCell(at, 10) == cell)
    val below = MultiLineInput.handleKey[String](s, InputKey.ArrowDown)._1
    assert(rows(below, 10).head == "a    b")
    assert(MultiLineInput.handleKey[String](below, InputKey.ArrowUp)._1.text == "a\tb\nc")

  test("a row with tabs scrolls sideways at exactly width cells with the cursor in view"):
    val line = "a\tb\t\tc" * 4
    for
      width <- 1 to 12
      col   <- 0 to line.length
    do
      val s = MultiLineInput.State(lines = Vector(line), cursorCol = col)
      assert(WCWidth.stringWidth(rows(s, width).head) == width)
      val lineCell = line.take(col).map(ch => if ch == '\t' then 4 else 1).sum
      assert(cursorCell(s, width) == math.min(lineCell, width - 1))

  test("a row without the cursor counts its tabs when it is clipped"):
    val s = MultiLineInput.State(lines = Vector("", "\tabc", "\tabcd", "abcde\tx"))
    assert(rows(s, 7).tail == List("    abc", "    ab…", "abcde …"))

  test("render returns Nil for non-positive size"):
    val s = MultiLineInput.State.empty
    assert(MultiLineInput.render(s, width = 0, height = 5).isEmpty)
    assert(MultiLineInput.render(s, width = 5, height = 0).isEmpty)

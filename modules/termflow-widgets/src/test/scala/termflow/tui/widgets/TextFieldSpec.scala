package termflow.tui.widgets

import org.scalatest.funsuite.AnyFunSuite
import termflow.tui.*
import termflow.tui.KeyDecoder.InputKey

class TextFieldSpec extends AnyFunSuite:

  given Theme = Theme.dark

  // --- State construction ---------------------------------------------------

  test("State.empty has empty buffer, cursor 0, no placeholder"):
    val s = TextField.State.empty
    assert(s.buffer == "")
    assert(s.cursor == 0)
    assert(s.placeholder == "")
    assert(s.isEmpty)
    assert(s.length == 0)

  test("State.withPlaceholder sets a hint without filling the buffer"):
    val s = TextField.State.withPlaceholder("name")
    assert(s.buffer == "")
    assert(s.placeholder == "name")
    assert(s.isEmpty)

  test("State.of pre-populates and parks the cursor at end"):
    val s = TextField.State.of("hello")
    assert(s.buffer == "hello")
    assert(s.cursor == 5)
    assert(!s.isEmpty)
    assert(s.length == 5)

  // --- handleKey: insertion -------------------------------------------------

  private def submitOpt: String => Option[String] = _ => None

  test("CharKey inserts at the cursor and advances it"):
    val (s1, _) = TextField.handleKey(TextField.State.empty, InputKey.CharKey('a'))(submitOpt)
    val (s2, _) = TextField.handleKey(s1, InputKey.CharKey('b'))(submitOpt)
    val (s3, _) = TextField.handleKey(s2, InputKey.CharKey('c'))(submitOpt)
    assert(s3.buffer == "abc")
    assert(s3.cursor == 3)

  test("CharKey inserts at the cursor position when not at end"):
    val s0      = TextField.State.of("ac")
    val s1      = s0.copy(cursor = 1) // between 'a' and 'c'
    val (s2, _) = TextField.handleKey(s1, InputKey.CharKey('b'))(submitOpt)
    assert(s2.buffer == "abc")
    assert(s2.cursor == 2)

  test("Supplementary inserts a surrogate pair at the cursor"):
    val s0      = TextField.State.of("ac")
    val s1      = s0.copy(cursor = 1)
    val (s2, _) = TextField.handleKey(s1, InputKey.Supplementary(0x1f600))(submitOpt)
    assert(s2.buffer == "a😀c")
    assert(s2.cursor == 3)

  test("Paste inserts the first line at the cursor"):
    val s0      = TextField.State.of("ac")
    val s1      = s0.copy(cursor = 1)
    val (s2, _) = TextField.handleKey(s1, InputKey.Paste("😀\nignored"))(submitOpt)
    assert(s2.buffer == "a😀c")
    assert(s2.cursor == 3)

  test("Backspace deletes a surrogate pair as one unit"):
    val s0      = TextField.State.of("a😀")
    val (s1, _) = TextField.handleKey(s0, InputKey.Backspace)(submitOpt)
    assert(s1.buffer == "a")
    assert(s1.cursor == 1)

  test("Delete removes a surrogate pair as one unit"):
    val s0      = TextField.State.of("a😀b").copy(cursor = 1)
    val (s1, _) = TextField.handleKey(s0, InputKey.Delete)(submitOpt)
    assert(s1.buffer == "ab")
    assert(s1.cursor == 1)

  // --- handleKey: deletion --------------------------------------------------

  test("Backspace removes the char before the cursor"):
    val s0      = TextField.State.of("abc")
    val (s1, _) = TextField.handleKey(s0, InputKey.Backspace)(submitOpt)
    assert(s1.buffer == "ab")
    assert(s1.cursor == 2)

  test("Backspace at cursor 0 is a no-op"):
    val s0      = TextField.State.of("abc").copy(cursor = 0)
    val (s1, _) = TextField.handleKey(s0, InputKey.Backspace)(submitOpt)
    assert(s1.buffer == "abc")
    assert(s1.cursor == 0)

  test("Delete removes the char at the cursor"):
    val s0      = TextField.State.of("abc").copy(cursor = 1) // between 'a' and 'b'
    val (s1, _) = TextField.handleKey(s0, InputKey.Delete)(submitOpt)
    assert(s1.buffer == "ac")
    assert(s1.cursor == 1)

  test("Delete at end-of-buffer is a no-op"):
    val s0      = TextField.State.of("abc")
    val (s1, _) = TextField.handleKey(s0, InputKey.Delete)(submitOpt)
    assert(s1.buffer == "abc")
    assert(s1.cursor == 3)

  // --- handleKey: cursor motion ---------------------------------------------

  test("ArrowLeft / ArrowRight move the cursor and clamp at the bounds"):
    val s0      = TextField.State.of("abc")
    val (s1, _) = TextField.handleKey(s0, InputKey.ArrowLeft)(submitOpt)
    assert(s1.cursor == 2)
    val (s2, _) = TextField.handleKey(s1, InputKey.ArrowLeft)(submitOpt)
    val (s3, _) = TextField.handleKey(s2, InputKey.ArrowLeft)(submitOpt)
    val (s4, _) = TextField.handleKey(s3, InputKey.ArrowLeft)(submitOpt)
    assert(s4.cursor == 0) // clamped, no underflow
    val (s5, _) = TextField.handleKey(s4, InputKey.ArrowRight)(submitOpt)
    assert(s5.cursor == 1)
    // Walk past end → clamp at length
    val (sEnd, _) = (1 to 10).foldLeft((s5, Option.empty[String])) { case ((acc, _), _) =>
      TextField.handleKey(acc, InputKey.ArrowRight)(submitOpt)
    }
    assert(sEnd.cursor == 3)

  test("ArrowLeft / ArrowRight step over a surrogate pair"):
    val s0        = TextField.State.of("a😀b")
    val (left, _) = TextField.handleKey(s0.copy(cursor = 3), InputKey.ArrowLeft)(submitOpt)
    assert(left.cursor == 1)
    val (right, _) = TextField.handleKey(left, InputKey.ArrowRight)(submitOpt)
    assert(right.cursor == 3)

  test("Home moves cursor to 0; End moves cursor to length"):
    val s0      = TextField.State.of("abc").copy(cursor = 2)
    val (s1, _) = TextField.handleKey(s0, InputKey.Home)(submitOpt)
    assert(s1.cursor == 0)
    val (s2, _) = TextField.handleKey(s1, InputKey.End)(submitOpt)
    assert(s2.cursor == 3)

  // --- handleKey: submit ----------------------------------------------------

  test("Enter calls onSubmit with the buffer and leaves the state unchanged"):
    val s0      = TextField.State.of("ready")
    val (s1, m) = TextField.handleKey(s0, InputKey.Enter)(b => Some(s"submitted:$b"))
    assert(s1 == s0) // form-style: keep the input around for the next focus
    assert(m.contains("submitted:ready"))

  test("Enter with onSubmit returning None still leaves state unchanged"):
    val s0      = TextField.State.of("nope")
    val (s1, m) = TextField.handleKey(s0, InputKey.Enter)(_ => None)
    assert(s1 == s0)
    assert(m.isEmpty)

  test("State.cleared resets buffer + cursor while preserving placeholder"):
    val s0 = TextField.State.of("hello").copy(placeholder = "name")
    val s1 = s0.cleared
    assert(s1.buffer == "")
    assert(s1.cursor == 0)
    assert(s1.placeholder == "name")

  test("prompt-style callers can clear via State.cleared after observing the submit msg"):
    // Demonstrates the recommended pattern for prompt-like usage where
    // Enter should both fire a Msg and reset the field.
    val s0      = TextField.State.of("query")
    val (s1, m) = TextField.handleKey(s0, InputKey.Enter)(b => Some(b))
    assert(m.contains("query"))
    val sNext = if m.isDefined then s1.cleared else s1
    assert(sNext.buffer == "" && sNext.cursor == 0)

  // --- handleKeyOrSubmit helper --------------------------------------------

  test("handleKeyOrSubmit dispatches submitMsg on Enter"):
    val s0      = TextField.State.of("ready")
    val (s1, m) = TextField.handleKeyOrSubmit(s0, InputKey.Enter)("submit!")
    assert(s1 == s0, "state must be preserved on Enter, same as handleKey")
    assert(m.contains("submit!"))

  test("handleKeyOrSubmit edits the buffer for non-Enter keys and returns None"):
    val s0       = TextField.State.empty
    val (s1, m1) = TextField.handleKeyOrSubmit(s0, InputKey.CharKey('a'))("submit!")
    assert(s1.buffer == "a")
    assert(s1.cursor == 1)
    assert(m1.isEmpty)
    val (s2, m2) = TextField.handleKeyOrSubmit(s1, InputKey.CharKey('b'))("submit!")
    assert(s2.buffer == "ab")
    assert(m2.isEmpty)

  test("handleKeyOrSubmit's submitMsg is by-name — not evaluated for non-Enter keys"):
    // If the by-name contract is broken, the counter would bump on every
    // keystroke; with a correct by-name param it only bumps on Enter.
    val counter = new java.util.concurrent.atomic.AtomicInteger(0)
    def makeMsg: String =
      counter.incrementAndGet()
      "hit"
    val s0 = TextField.State.empty
    // 5 non-Enter keys — makeMsg must not fire
    val (s1, _) = TextField.handleKeyOrSubmit(s0, InputKey.CharKey('h'))(makeMsg)
    val (s2, _) = TextField.handleKeyOrSubmit(s1, InputKey.CharKey('i'))(makeMsg)
    val (s3, _) = TextField.handleKeyOrSubmit(s2, InputKey.ArrowLeft)(makeMsg)
    val (s4, _) = TextField.handleKeyOrSubmit(s3, InputKey.ArrowRight)(makeMsg)
    val (s5, _) = TextField.handleKeyOrSubmit(s4, InputKey.Backspace)(makeMsg)
    assert(counter.get() == 0, s"makeMsg should not have fired; counter=${counter.get()}")
    // Finally, an Enter — now it should fire exactly once.
    val (_, msg) = TextField.handleKeyOrSubmit(s5, InputKey.Enter)(makeMsg)
    assert(counter.get() == 1)
    assert(msg.contains("hit"))

  test("global keys (Ctrl+C, Ctrl+D) are NOT handled — pass through unchanged"):
    val s0       = TextField.State.of("abc")
    val (s1, m1) = TextField.handleKey(s0, InputKey.Ctrl('C'))(submitOpt)
    val (s2, m2) = TextField.handleKey(s0, InputKey.Ctrl('D'))(submitOpt)
    assert(s1 == s0 && m1.isEmpty)
    assert(s2 == s0 && m2.isEmpty)

  // --- view rendering -------------------------------------------------------

  private def render(v: VNode, width: Int): (Array[Char], Array[Style]) =
    val frame = AnsiRenderer.buildFrame(RootNode(width, 1, List(v), None))
    val chars = (0 until width).map(c => frame.cells(0)(c).ch).toArray
    val style = (0 until width).map(c => frame.cells(0)(c).style).toArray
    (chars, style)

  test("unfocused render with empty buffer + placeholder shows the placeholder"):
    val s       = TextField.State.withPlaceholder("name…")
    val v       = TextField.view(s, lineWidth = 10)
    val (cs, _) = render(v, 10)
    assert(cs.mkString == "name…     ")

  test("unfocused render with empty buffer + no placeholder shows blanks"):
    val v       = TextField.view(TextField.State.empty, lineWidth = 5)
    val (cs, _) = render(v, 5)
    assert(cs.mkString == "     ")

  test("a tab takes the same cells focused and unfocused"):
    val s = TextField.State.of("a\tb")
    for focused <- List(true, false) do
      val (cs, _) = render(TextField.view(s, lineWidth = 8, focused = focused), 8)
      assert(cs.mkString == "a    b  ")

  test("unfocused render of populated buffer shows the buffer left-aligned"):
    val v       = TextField.view(TextField.State.of("hi"), lineWidth = 6)
    val (cs, _) = render(v, 6)
    assert(cs.mkString == "hi    ")

  test("focused render shows an inverse-video cursor cell"):
    val s            = TextField.State.of("hi") // cursor at 2 (past end)
    val v            = TextField.view(s, lineWidth = 5, focused = true)
    val (cs, styles) = render(v, 5)
    assert(cs.mkString == "hi   ")
    // Cell 0 ('h'): theme.primary fg, no bg
    assert(styles(0).fg == Theme.dark.primary)
    assert(styles(0).bg == Color.Default)
    // Cell 2 (cursor on space past end): inverse video.
    assert(styles(2) == Theme.dark.inverse)
    // Cells past cursor: normal style.
    assert(styles(3).bg == Color.Default)

  test("focused render with cursor in the middle paints the right cell"):
    val s            = TextField.State.of("abc").copy(cursor = 1) // between 'a' and 'b'
    val v            = TextField.view(s, lineWidth = 4, focused = true)
    val (cs, styles) = render(v, 4)
    assert(cs.mkString == "abc ")
    // Cursor is on 'b' — that cell should be inverse-video.
    assert(styles(1) == Theme.dark.inverse)
    // 'a' and 'c' are plain.
    assert(styles(0).bg == Color.Default)
    assert(styles(2).bg == Color.Default)

  test("focused render hides the placeholder"):
    val s            = TextField.State.withPlaceholder("name")
    val v            = TextField.view(s, lineWidth = 6, focused = true)
    val (cs, styles) = render(v, 6)
    // Placeholder must not appear; field is blank with cursor at col 0.
    assert(cs.mkString == "      ")
    assert(styles(0) == Theme.dark.inverse) // cursor inverse-video on first cell

  /** Focused row split at the cursor: `(before, cursor cell, after)`. */
  private def focusedRow(buffer: String, cursor: Int, lineWidth: Int): (String, String, String) =
    TextField.view(TextField.State(buffer, cursor), lineWidth = lineWidth, focused = true) match
      case TextNode(_, _, List(before, cell, after), _) =>
        assert(cell.style == Theme.dark.inverse)
        (before.txt, cell.txt, after.txt)
      case other => fail(s"expected three segments, got $other")

  test("focused render scrolls to keep the cursor and the text before it visible"):
    val s            = TextField.State.of("abcdefgh") // cursor at 8
    val v            = TextField.view(s, lineWidth = 4, focused = true)
    val (cs, styles) = render(v, 4)
    assert(cs.mkString == "fgh ")
    assert(styles(3) == Theme.dark.inverse)

  test("focused render scrolls to a cursor in the middle of a long buffer"):
    assert(focusedRow("abcdefgh", 5, 4) == ("cde", "f", ""))
    assert(focusedRow("abcdefgh", 1, 4) == ("a", "b", "cd"))

  test("cursor after text that exactly fills the field scrolls by one cell"):
    assert(focusedRow("abcd", 4, 4) == ("bcd", " ", ""))
    assert(focusedRow("abcd", 3, 4) == ("abc", "d", ""))

  test("unfocused render of a long buffer shows its start"):
    val (cs, _) = render(TextField.view(TextField.State.of("abcdefgh"), lineWidth = 4), 4)
    assert(cs.mkString == "abcd")

  test("focused render keeps wide glyphs whole at the scroll boundary"):
    // Half of the first glyph would be scrolled off, so all of it goes.
    assert(focusedRow("你好", 2, 4) == ("好", " ", " "))
    assert(focusedRow("abc中", 3, 4) == ("bc", "中", ""))

  test("focused render keeps combining marks with their base character"):
    // Scrolling past the first 'e' must not leave its accent at the row start.
    assert(focusedRow("e\u0301abc", 5, 4) == ("abc", " ", ""))
    assert(focusedRow("abe\u0301", 2, 3) == ("ab", "e\u0301", ""))
    assert(focusedRow("abe\u0301", 3, 3) == ("ab", "e\u0301", ""))

  test("the arrow keys never stop between a letter and its marks"):
    List(
      "\u05e9\u05b8\u05c1\u05dc\u05d5\u05b9\u05dd",       // Hebrew
      "\u0645\u064f\u062d\u064e\u0645\u0651\u064e\u062f", // Arabic
      "\u0e17\u0e35\u0e48\u0e19\u0e35\u0e48",             // Thai
      "\u0939\u093f\u0928\u094d\u0926\u0940"              // Devanagari
    ).foreach { word =>
      def stops(from: Int, key: KeyDecoder.InputKey) =
        Iterator
          .iterate(TextField.State(word, from))(s => TextField.handleKey(s, key)(_ => None)._1)
          .map(_.cursor)
          .take(word.length + 1)
          .toList
          .distinct
      val right   = stops(0, KeyDecoder.InputKey.ArrowRight)
      val columns = right.map(i => WCWidth.stringWidth(word.take(i)))
      assert(right.last == word.length)
      assert(columns == columns.distinct, "every step moves the cursor on screen")
      right.init.foreach(i => assert(WCWidth.charWidth(word(i)) > 0, s"$word at $i"))
      assert(stops(word.length, KeyDecoder.InputKey.ArrowLeft) == right.reverse)
    }

  test("focused render draws the cursor on a whole surrogate pair"):
    val emoji = "\ud83d\ude00"
    assert(focusedRow("a" + emoji, 1, 4) == ("a", emoji, " "))
    assert(focusedRow("a" + emoji, 2, 4) == ("a", emoji, " "))

  test("focused render draws the cursor on a whole symbol in its emoji form"):
    val desktop = "\ud83d\udda5\ufe0f"
    // At each index inside the symbol the cursor shows on all of it, two cells wide.
    (1 to 3).foreach(cursor => assert(focusedRow("a" + desktop + "b", cursor, 5) == ("a", desktop, "b ")))
    assert(focusedRow("abc" + desktop, 3, 4) == ("bc", desktop, ""))
    assert(focusedRow(desktop + "abc", 6, 5) == ("abc", " ", " "))
    val right = TextField.handleKey(TextField.State("a" + desktop + "b", 1), KeyDecoder.InputKey.ArrowRight)(_ => None)
    assert(right._1.cursor == 4)

  test("focused render clamps a cursor outside the buffer"):
    assert(focusedRow("abcdef", 99, 4) == ("def", " ", ""))
    assert(focusedRow("abcdef", -5, 4) == ("", "a", "bcd"))

  test("focused render is exactly lineWidth cells with a visible cursor"):
    for
      buffer <- List(
        "",
        "abcdef",
        "你好吗",
        "a你b好",
        "e\u0301e\u0301e\u0301",
        "\u0301a",
        "\u200b",
        "a\u26a0\ufe0fb1\ufe0f\u20e3",
        "\u05e9\u05b8\u05c1\u05dc\u05d5\u05b9\u05dd",
        "\u0939\u093f\u0928\u094d\u0926\u0940",
        "\ud83d\ude00x\ud83d\ude00",
        "a\tb"
      )
      cursor    <- -1 to buffer.length + 1
      lineWidth <- -1 to 8
    do
      val (before, cell, after) = focusedRow(buffer, cursor, lineWidth)
      val clue                  = s"[$buffer] cursor=$cursor lineWidth=$lineWidth"
      assert(WCWidth.stringWidth(before + cell + after) == TextField.width(lineWidth), clue)
      assert(WCWidth.stringWidth(cell) >= 1, clue)

  test("focused field with wide chars and cursor at end renders without crashing"):
    // Regression: cursor (a UTF-16 offset) was used to index the
    // display-cell-measured padded string, throwing StringIndexOutOfBounds
    // once the buffer held wide glyphs.
    val s     = TextField.State(buffer = "你好", cursor = 2)
    val v     = TextField.view(s, lineWidth = 4, focused = true)
    val frame = AnsiRenderer.buildFrame(RootNode(4, 1, List(v), None))
    assert(frame.width == 4)

  test("focused cursor lands on the whole wide glyph (no surrogate/half-char split)"):
    // buffer "a中b", cursor after 'a' (offset 1) → cursor cell is the wide 中.
    val s = TextField.State(buffer = "a中b", cursor = 1)
    val v = TextField.view(s, lineWidth = 6, focused = true)
    assert(v.asInstanceOf[TextNode].txt(1).txt == "中")

  test("wide glyphs render intact without overpadding"):
    val v     = TextField.view(TextField.State.of("中"), lineWidth = 3)
    val frame = AnsiRenderer.buildFrame(RootNode(3, 1, List(v), None))
    assert(frame.cells(0)(0).glyph == "中")
    assert(frame.cells(0)(0).width == 2)
    assert(frame.cells(0)(1).width == 0, "continuation cell after wide glyph")
    assert(frame.cells(0)(2).ch == ' ')

  test("TextField.width reports lineWidth (clamped to >= 1)"):
    assert(TextField.width(20) == 20)
    assert(TextField.width(0) == 1)
    assert(TextField.width(-3) == 1)

  test("TextField composes inside Layout.column with predictable measure"):
    val a = TextField.view(TextField.State.of("alice"), lineWidth = 10)
    val b = TextField.view(TextField.State.of("bob"), lineWidth = 10)
    val c = Layout.column(gap = 1)(a, b)
    assert(c.measure == (10, 3)) // 10 wide, two rows + 1 gap

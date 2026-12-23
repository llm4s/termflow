package termflow.tui

import org.scalatest.funsuite.AnyFunSuite

import java.io.StringReader
import java.io.StringWriter

class AnsiRendererSpec extends AnyFunSuite:

  test("buildFrame makes room for the cursor cell of an InputNode child"):
    val inp = InputNode(XCoord(2), YCoord(1), "ab", Style())
    assert(AnsiRenderer.buildFrame(RootNode(1, 1, List(inp), None)).width == 4)

  test("moveTo generates correct ANSI escape sequence"):
    assert(AnsiRenderer.moveTo(XCoord(1), YCoord(1)) == "[1;1H")
    assert(AnsiRenderer.moveTo(XCoord(10), YCoord(5)) == "[5;10H")
    assert(AnsiRenderer.moveTo(XCoord(80), YCoord(24)) == "[24;80H")

  test("moveTo with Coord generates correct ANSI escape sequence"):
    assert(AnsiRenderer.moveTo(Coord(XCoord(1), YCoord(1))) == "[1;1H")
    assert(AnsiRenderer.moveTo(Coord(XCoord(10), YCoord(5))) == "[5;10H")

  test("XCoord arithmetic works correctly"):
    val x = XCoord(5)
    assert((x + 3).value == 8)
    assert((x - 2).value == 3)

  test("YCoord arithmetic works correctly"):
    val y = YCoord(10)
    assert((y + 5).value == 15)
    assert((y - 3).value == 7)

  test("Color ordinal values are correct"):
    assert(Color.Default.ordinal == 0)
    assert(Color.Black.ordinal == 1)
    assert(Color.Red.ordinal == 2)
    assert(Color.Green.ordinal == 3)
    assert(Color.Yellow.ordinal == 4)
    assert(Color.Blue.ordinal == 5)
    assert(Color.Magenta.ordinal == 6)
    assert(Color.Cyan.ordinal == 7)
    assert(Color.White.ordinal == 8)

  test("Style defaults are correct"):
    val style = Style()
    assert(style.fg == Color.Default)
    assert(style.bg == Color.Default)
    assert(!style.bold)
    assert(!style.underline)
    assert(!style.border)

  test("ANSI constants are correctly defined"):
    assert(ANSI.saveCursor == "[s")
    assert(ANSI.restoreCursor == "[u")
    assert(ANSI.enterAltBuffer == "[?1049h")
    assert(ANSI.exitAltBuffer == "[?1049l")
    assert(ANSI.clearScreen == "[2J")
    assert(ANSI.homeCursor == "[H")
    assert(ANSI.hideCursor == "[?25l")
    assert(ANSI.showCursor == "[?25h")
    assert(ANSI.enableBracketedPaste == "[?2004h")
    assert(ANSI.disableBracketedPaste == "[?2004l")
    assert(ANSI.enableMouse.contains("?1006h"))
    assert(ANSI.disableMouse.contains("?1006l"))

  test("clearPatch returns the clear-screen sequence"):
    assert(AnsiRenderer.clearPatch == ANSI.clearScreen)

  test("AnsiRenderer.clear writes the clear-screen sequence to the backend"):
    val out = new StringWriter()
    val backend = new TerminalBackend:
      override def reader        = new StringReader("")
      override def writer        = out
      override def width: Int    = 10
      override def height: Int   = 10
      override def close(): Unit = ()
    given TerminalBackend = backend
    AnsiRenderer.clear()
    assert(out.toString == ANSI.clearScreen)

  test("buildFrame + diff draw bordered boxes, styled text, and input cursor"):
    val root = RootNode(
      width = 80,
      height = 24,
      children = List(
        BoxNode(
          x = XCoord(1),
          y = YCoord(1),
          width = 5,
          height = 3,
          children = List(TextNode(XCoord(2), YCoord(2), List(Text("x", Style(bold = true))))),
          style = Style(fg = Color.Green, border = true)
        )
      ),
      input = Some(InputNode(XCoord(1), YCoord(4), prompt = "ab", style = Style(fg = Color.Red), cursor = 1))
    )

    val out = diffOut(root)
    assert(out.contains("┌"))
    assert(out.contains("└"))
    assert(!out.contains("╭"), "default chars should be sharp, not rounded")

    val rounded = root.copy(children = root.children.collect { case b @ BoxNode(_, _, _, _, _, _, _, _) =>
      b.copy(chars = BorderChars.rounded)
    })
    val outR = diffOut(rounded)
    assert(outR.contains("╭"))
    assert(outR.contains("╯"))
    assert(!outR.contains("┌"), "rounded chars should not produce sharp corners")

    val frame  = AnsiRenderer.buildFrame(rounded)
    val topRow = frame.cells(0).map(_.ch).mkString
    val botRow = frame.cells(2).map(_.ch).mkString
    assert(topRow.contains('╭') && topRow.contains('╮'), s"top row should have rounded corners: $topRow")
    assert(botRow.contains('╰') && botRow.contains('╯'), s"bottom row should have rounded corners: $botRow")
    assert(out.contains("[1m"))
    assert(!out.contains(ANSI.hideCursor))
    assert(out.contains("[2K"))
    assert(out.contains(AnsiRenderer.moveTo(XCoord(2), YCoord(4))))

  test("buildFrame clamps the input cursor to the end and pads the input to its width"):
    val root = RootNode(
      width = 80,
      height = 24,
      children = Nil,
      input = Some(
        InputNode(
          XCoord(10),
          YCoord(5),
          prompt = "abc",
          style = Style(fg = Color.Blue),
          cursor = 999,
          lineWidth = 8
        )
      )
    )

    val frame = AnsiRenderer.buildFrame(root)
    val field = frame.cells(4).slice(9, 17)
    assert(field.map(_.ch).mkString == "abc     ")
    assert(field.forall(_.style == Style(fg = Color.Blue)))
    assert(frame.cursor.contains(Coord(XCoord(13), YCoord(5))))

  test("buildFrame clips the input viewport to the remaining terminal width"):
    val root = RootNode(
      width = 12,
      height = 6,
      children = Nil,
      input = Some(
        InputNode(
          XCoord(10),
          YCoord(5),
          prompt = "abcdef",
          style = Style(fg = Color.Blue),
          cursor = 6,
          lineWidth = 8
        )
      )
    )

    val frame = AnsiRenderer.buildFrame(root)
    assert(frame.width == 12)
    assert(frame.cells(4).map(_.ch).mkString == " " * 9 + "def")
    assert(frame.cursor.contains(Coord(XCoord(12), YCoord(5))))

  test("buildFrame expands to fit rendered extents beyond declared root height"):
    val root = RootNode(
      width = 10,
      height = 2,
      children = List(TextNode(XCoord(1), YCoord(7), List(Text("tail", Style())))),
      input = None
    )

    val frame = AnsiRenderer.buildFrame(root)
    assert(frame.width >= 10)
    assert(frame.height >= 7)

  test("buildFrame keeps a fixed prompt prefix visible while horizontally scrolling"):
    val root = RootNode(
      width = 12,
      height = 4,
      children = Nil,
      input = Some(
        InputNode(
          XCoord(2),
          YCoord(3),
          prompt = ">> abcdef",
          style = Style(fg = Color.Green),
          cursor = 9,
          lineWidth = 6,
          prefixLength = 3
        )
      )
    )

    val frame = AnsiRenderer.buildFrame(root)
    assert(frame.cells(2)(1).ch == '>')
    assert(frame.cells(2)(2).ch == '>')
    assert(frame.cells(2)(3).ch == ' ')
    assert(frame.cells(2)(4).ch == 'd')
    assert(frame.cells(2)(5).ch == 'e')
    assert(frame.cells(2)(6).ch == 'f')
    assert(frame.cursor.contains(Coord(XCoord(8), YCoord(3))))

  /** The text of a 1-based row after drawing `prev` and then only the changes to `curr`. */
  private def rowAfterDiff(prev: RootNode, curr: RootNode, row: Int): String =
    val before   = AnsiRenderer.buildFrame(prev)
    val terminal = new TerminalEmulator(before.width, before.height)
    terminal.write(AnsiRenderer.renderDiff(None, before))
    terminal.write(AnsiRenderer.renderDiff(Some(before), AnsiRenderer.buildFrame(curr)))
    terminal.rowText(row)

  test("renderDiff clears removed trailing text"):
    val prev = RootNode(
      width = 10,
      height = 3,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("abcdef", Style())))),
      input = None
    )
    val curr = RootNode(
      width = 10,
      height = 3,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("ab", Style())))),
      input = None
    )

    assert(rowAfterDiff(prev, curr, row = 1) == "ab        ")

  test("renderDiff emits no output for identical frame"):
    val root = RootNode(
      width = 10,
      height = 3,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("same", Style())))),
      input = Some(InputNode(XCoord(1), YCoord(3), "[]> ", Style(), cursor = 4))
    )

    val frame = AnsiRenderer.buildFrame(root)
    val ansi  = AnsiRenderer.renderDiff(Some(frame), frame)
    assert(ansi.isEmpty)

  test("renderDiff restores cursor when content changes even if cursor position is unchanged"):
    val prev = RootNode(
      width = 20,
      height = 4,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("tick-1", Style())))),
      input = Some(InputNode(XCoord(2), YCoord(4), "[]> ", Style(), cursor = 4))
    )
    val curr = RootNode(
      width = 20,
      height = 4,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("tick-2", Style())))),
      input = Some(InputNode(XCoord(2), YCoord(4), "[]> ", Style(), cursor = 4))
    )

    val ansi = AnsiRenderer.renderDiff(Some(AnsiRenderer.buildFrame(prev)), AnsiRenderer.buildFrame(curr))
    assert(ansi.contains(AnsiRenderer.moveTo(XCoord(6), YCoord(4))))

  test("renderDiff moves the hardware cursor when cursor moves without repainting the row"):
    val prev = RootNode(
      width = 20,
      height = 5,
      children = Nil,
      input = Some(InputNode(XCoord(2), YCoord(4), "[]> new abcdefg", Style(), cursor = 12))
    )
    val curr = RootNode(
      width = 20,
      height = 5,
      children = Nil,
      input = Some(InputNode(XCoord(2), YCoord(4), "[]> new abcdefg", Style(), cursor = 8))
    )

    val ansi = AnsiRenderer.renderDiff(Some(AnsiRenderer.buildFrame(prev)), AnsiRenderer.buildFrame(curr))
    assert(ansi.contains(AnsiRenderer.moveTo(XCoord(10), YCoord(4))))
    assert(!ansi.contains("[2K"))

  test("renderDiff clears removed rows when current frame shrinks"):
    val prev = RootNode(
      width = 12,
      height = 6,
      children = List(TextNode(XCoord(1), YCoord(5), List(Text("footer", Style())))),
      input = None
    )
    val curr = RootNode(
      width = 12,
      height = 3,
      children = Nil,
      input = None
    )

    val ansi = AnsiRenderer.renderDiff(Some(AnsiRenderer.buildFrame(prev)), AnsiRenderer.buildFrame(curr))
    assert(ansi.contains(AnsiRenderer.moveTo(XCoord(1), YCoord(5))))
    assert(ansi.contains("[2K"))

  test("renderDiff clears stale prompt tail when input text shrinks"):
    val prev = RootNode(
      width = 20,
      height = 5,
      children = Nil,
      input = Some(InputNode(XCoord(1), YCoord(4), "[]> hello", Style(), cursor = 8))
    )
    val curr = RootNode(
      width = 20,
      height = 5,
      children = Nil,
      input = Some(InputNode(XCoord(1), YCoord(4), "[]> hi", Style(), cursor = 6))
    )

    assert(rowAfterDiff(prev, curr, row = 4) == "[]> hi              ")

  test("renderDiff does not write past right edge for bordered box updates"):
    val prev = RootNode(
      width = 10,
      height = 4,
      children = List(
        BoxNode(
          x = XCoord(1),
          y = YCoord(1),
          width = 10,
          height = 4,
          children = List(TextNode(XCoord(2), YCoord(2), List(Text("tick-1", Style())))),
          style = Style(fg = Color.Blue, border = true)
        )
      ),
      input = None
    )
    val curr = RootNode(
      width = 10,
      height = 4,
      children = List(
        BoxNode(
          x = XCoord(1),
          y = YCoord(1),
          width = 10,
          height = 4,
          children = List(TextNode(XCoord(2), YCoord(2), List(Text("tick-2", Style())))),
          style = Style(fg = Color.Blue, border = true)
        )
      ),
      input = None
    )

    val frame = AnsiRenderer.buildFrame(curr)
    assert(frame.cells(0)(9).ch == '┐')
    assert(frame.cells(3)(9).ch == '┘')
    assert(frame.cells(1)(9).ch == '│')

    val ansi = AnsiRenderer.renderDiff(Some(AnsiRenderer.buildFrame(prev)), frame)
    assert(!ansi.contains(";11H"))

  test("diff reports changed cell count and emitted ANSI"):
    val prev = RootNode(
      width = 6,
      height = 2,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("aa", Style())))),
      input = None
    )
    val curr = RootNode(
      width = 6,
      height = 2,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("ab", Style())))),
      input = None
    )

    val result = AnsiRenderer.diff(Some(AnsiRenderer.buildFrame(prev)), AnsiRenderer.buildFrame(curr))
    assert(result.changedCells == 1)
    assert(result.changedRows == 1)
    assert(result.ansi.nonEmpty)

  // ---- Extended style attributes ----

  private def styleSgr(s: Style, extendedStyles: Boolean = true): String =
    val root = RootNode(
      width = 10,
      height = 1,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("x", s)))),
      input = None
    )
    AnsiRenderer.diff(None, AnsiRenderer.buildFrame(root), ColorDepth.Ansi8, extendedStyles).ansi

  test("italic, dim, reverse, blink, strikethrough emit their SGR codes when supported"):
    val out = styleSgr(
      Style(italic = true, dim = true, reverse = true, blink = true, strikethrough = true)
    )
    assert(out.contains("\u001b[2m"), s"dim missing: $out")
    assert(out.contains("\u001b[3m"), s"italic missing: $out")
    assert(out.contains("\u001b[5m"), s"blink missing: $out")
    assert(out.contains("\u001b[7m"), s"reverse missing: $out")
    assert(out.contains("\u001b[9m"), s"strikethrough missing: $out")

  test("extended style codes are stripped when capability is disabled, bold/underline still emit"):
    val out =
      styleSgr(Style(bold = true, underline = true, italic = true, reverse = true), extendedStyles = false)
    assert(out.contains("\u001b[1m"), s"bold should still emit: $out")
    assert(out.contains("\u001b[4m"), s"underline should still emit: $out")
    assert(!out.contains("\u001b[3m"), s"italic should be stripped: $out")
    assert(!out.contains("\u001b[7m"), s"reverse should be stripped: $out")

  test("Style defaults leave all extended attributes off"):
    val s = Style()
    assert(!s.italic && !s.dim && !s.reverse && !s.strikethrough && !s.blink)
    val out = styleSgr(s)
    Seq("\u001b[2m", "\u001b[3m", "\u001b[5m", "\u001b[7m", "\u001b[9m").foreach { code =>
      assert(!out.contains(code), s"unexpected code $code in: $out")
    }

  // ---- Unicode display width ----

  test("buildFrame places a wide CJK glyph in one cell + a width=0 continuation"):
    val root = RootNode(
      width = 6,
      height = 1,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("中A", Style())))),
      input = None
    )
    val frame = AnsiRenderer.buildFrame(root)
    assert(frame.cells(0)(0).ch == '中')
    assert(frame.cells(0)(0).width == 2)
    assert(frame.cells(0)(1).width == 0, "continuation cell after wide glyph")
    assert(frame.cells(0)(2).ch == 'A')
    assert(frame.cells(0)(2).width == 1)

  test("buildFrame does not crash on a combining mark drawn off-grid"):
    // Regression: an overlay anchored beyond the frame the grid was sized
    // for, whose child carries a combining mark, used to hit an unchecked
    // `cells(y - 1)(lastGlyphCol - 1)` access and throw
    // ArrayIndexOutOfBounds, crashing the render loop.
    val child   = TextNode(XCoord(1), YCoord(1), List(Text("á", Style())))
    val overlay = Overlay(OverlayPosition.At(XCoord(10), YCoord(10)), width = 2, height = 1, children = List(child))
    val root    = RootNode(width = 5, height = 3, children = Nil, input = None, overlays = List(overlay))
    val frame   = AnsiRenderer.buildFrame(root)
    assert(frame.width == 5 && frame.height == 3)

  test("buildFrame preserves supplementary emoji glyphs instead of lone surrogates"):
    val root = RootNode(
      width = 4,
      height = 1,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("😀A", Style())))),
      input = None
    )
    val frame = AnsiRenderer.buildFrame(root)
    assert(frame.cells(0)(0).glyph == "😀")
    assert(frame.cells(0)(0).width == 2)
    assert(frame.cells(0)(1).width == 0, "continuation cell after supplementary emoji")
    assert(frame.cells(0)(2).glyph == "A")

  test("renderDiff emits the wide glyph once and skips its continuation cell"):
    val root = RootNode(
      width = 4,
      height = 1,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("中A", Style())))),
      input = None
    )
    val ansi    = AnsiRenderer.renderDiff(None, AnsiRenderer.buildFrame(root))
    val zhCount = ansi.count(_ == '中')
    val aCount  = ansi.count(_ == 'A')
    assert(zhCount == 1, s"wide glyph should appear exactly once in: $ansi")
    assert(aCount == 1, s"narrow glyph should appear exactly once in: $ansi")

  test("renderDiff emits a supplementary emoji glyph intact"):
    val root = RootNode(
      width = 4,
      height = 1,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("😀A", Style())))),
      input = None
    )
    val ansi = AnsiRenderer.renderDiff(None, AnsiRenderer.buildFrame(root))
    assert(ansi.contains("😀"), s"emoji glyph should appear intact in: $ansi")
    assert(ansi.count(_ == 'A') == 1, s"narrow glyph should appear exactly once in: $ansi")

  test("nodeExtents accounts for wide-char display width"):
    val root = RootNode(
      width = 1,
      height = 1,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("中日韓", Style())))),
      input = None
    )
    val frame = AnsiRenderer.buildFrame(root)
    assert(frame.width >= 6, s"expected frame width >= 6, got ${frame.width}")

  test("input viewport bounds wide-char text to the declared cell width"):
    // prompt is 4 CJK glyphs = 8 cells; lineWidth is 4 cells. The viewport
    // must show only the last two glyphs (4 cells), not slice 4 *chars*
    // (8 cells) and overflow. Cursor sits at the end.
    val root = RootNode(
      width = 20,
      height = 1,
      children = Nil,
      input = Some(InputNode(XCoord(1), YCoord(1), prompt = "你好世界", style = Style(), cursor = 4, lineWidth = 4))
    )
    val frame = AnsiRenderer.buildFrame(root)
    assert(frame.cells(0)(0).glyph == "世", "first visible cell is the scrolled-to glyph")
    assert(frame.cells(0)(1).width == 0, "continuation cell after wide glyph")
    assert(frame.cells(0)(2).glyph == "界")
    assert(frame.cells(0)(3).width == 0, "continuation cell after wide glyph")
    assert(frame.cells(0)(4).ch == ' ', "nothing rendered past the 4-cell budget")
    assert(frame.cursor.contains(Coord(XCoord(5), YCoord(1))), "hardware cursor lands one cell past the last glyph")

  // ---- diff / depth & extended overloads ----

  test("diff default overload uses Ansi8 depth and extended styles"):
    val root = RootNode(
      width = 6,
      height = 1,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("hi", Style(fg = Color.Red))))),
      input = None
    )
    val out = diffOut(root)
    assert(out.contains("[31m"), s"red SGR missing: $out")
    assert(out.contains("hi"))

  test("diff (depth-only overload) honours the supplied depth"):
    val root = RootNode(
      width = 6,
      height = 1,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("hi", Style(fg = Color.Rgb(10, 20, 30)))))),
      input = None
    )
    val out = AnsiRenderer.diff(None, AnsiRenderer.buildFrame(root), ColorDepth.Truecolor).ansi
    assert(out.contains("[38;2;10;20;30m"), s"truecolor SGR missing: $out")

  test("diff with (depth, extendedStyles) overload honours both for the input"):
    val root = RootNode(
      width = 20,
      height = 5,
      children = Nil,
      input = Some(
        InputNode(
          XCoord(1),
          YCoord(2),
          "abc",
          Style(fg = Color.Rgb(1, 2, 3), italic = true),
          cursor = 1
        )
      )
    )
    val frame      = AnsiRenderer.buildFrame(root)
    val truecolor  = AnsiRenderer.diff(None, frame, ColorDepth.Truecolor, extendedStyles = true).ansi
    val noExtended = AnsiRenderer.diff(None, frame, ColorDepth.Truecolor, extendedStyles = false).ansi
    assert(truecolor.contains("[3m"), s"italic SGR missing: $truecolor")
    assert(!noExtended.contains("[3m"), s"italic SGR should be stripped: $noExtended")
    assert(truecolor.contains("[38;2;1;2;3m"))

  // ---- Overlays ----

  test("modal overlay suppresses base-view input but renders overlay input"):
    val overlay = Overlay(
      width = 10,
      height = 3,
      children = Nil,
      input = Some(InputNode(XCoord(2), YCoord(2), "modal", Style(), cursor = 5)),
      position = OverlayPosition.TopLeft,
      inputCapture = InputCapture.Modal
    )
    val root = RootNode(
      width = 20,
      height = 6,
      children = Nil,
      input = Some(InputNode(XCoord(1), YCoord(5), "base", Style(), cursor = 4)),
      overlays = List(overlay)
    )
    val out = diffOut(root)
    assert(out.contains("modal"))
    assert(!out.contains("base"))

  // ---- Layout in RootNode ----

  test("buildFrame resolves a RootNode-level Layout into the cell grid"):
    import termflow.tui.ScreenPrelude.*
    val layout = Layout.Column(
      gap = 0,
      children = List(
        Layout.Elem(TextNode(1.x, 1.y, List(Text("alpha", Style())))),
        Layout.Elem(TextNode(1.x, 1.y, List(Text("beta", Style()))))
      )
    )
    val root = RootNode(
      width = 20,
      height = 4,
      children = Nil,
      input = None,
      layout = Some(layout)
    )
    val frame = AnsiRenderer.buildFrame(root)
    val row0  = frame.cells(0).map(_.ch).mkString.trim
    val row1  = frame.cells(1).map(_.ch).mkString.trim
    assert(row0.startsWith("alpha"))
    assert(row1.startsWith("beta"))

  // ---- control characters in displayed text ----

  /** What is left once the renderer's own CSI sequences are removed. */
  private def printedText(ansi: String): String =
    ansi.replaceAll("\u001b\\[[0-9;?]*[A-Za-z]", "")

  private def diffOut(root: RootNode): String =
    AnsiRenderer.diff(None, AnsiRenderer.buildFrame(root)).ansi

  private def textRoot(txt: String): RootNode =
    RootNode(40, 1, List(TextNode(XCoord(1), YCoord(1), List(Text(txt, Style())))), None)

  private def inputRoot(txt: String): RootNode =
    RootNode(40, 1, Nil, Some(InputNode(XCoord(1), YCoord(1), txt, Style())))

  private val controlChars = (0x00 to 0x1f) ++ (0x7f to 0x9f)

  // The regex in `printedText` would hide a leaked CSI, but it would also eat
  // the "[31m" remainder, so exact equality catches both.
  private val injections = List(
    "a\u001b]0;pwned\u0007b" -> "a]0;pwnedb",
    "a\u001b[31mb"           -> "a[31mb",
    "a\u009b31mb"            -> "a31mb"
  ) ++ controlChars.map(c => s"a${c.toChar}b" -> "ab")

  test("control characters in text and input never reach the terminal"):
    injections.foreach { case (raw, expected) =>
      val hint = raw.map(_.toInt.toHexString).mkString(" ")
      assert(printedText(diffOut(textRoot(raw))) == expected, s"diff, text: $hint")
      assert(printedText(diffOut(inputRoot(raw))).trim == expected, s"diff, input: $hint")
    }

  test("control characters are absent from the frame's cells and take no column"):
    val frame = AnsiRenderer.buildFrame(textRoot("a\r\u0000\u001bb"))
    assert(frame.cells(0).take(2).map(_.glyph).toList == List("a", "b"))

  test("a tab takes four cells in text, layouts and input"):
    val parts = TextNode(XCoord(1), YCoord(1), List(Text("a\t", Style()), Text("b", Style())))
    val frame = AnsiRenderer.buildFrame(RootNode(8, 1, List(parts), None))
    assert(frame.cells(0).map(_.glyph).mkString == "a    b  ")
    assert(Layout.Elem(parts).measure == (6, 1))

    val input: InputNode = InputNode(XCoord(1), YCoord(1), "a\tbc", Style(), cursor = 2, lineWidth = 8)
    val typed            = AnsiRenderer.buildFrame(RootNode(10, 1, Nil, Some(input)))
    assert(typed.cells(0).map(_.glyph).mkString == "a    bc   ")
    assert(typed.cursor.contains(Coord(XCoord(6), YCoord(1))))

  test("zero-width characters still attach to the previous glyph"):
    val zwj = "\ud83d\udc68\u200d\ud83d\udcbb"
    List("e\u0301", "\u2764\ufe0f", zwj).foreach(txt => assert(printedText(diffOut(textRoot(txt))) == txt))
    // A dropped control character does not detach the mark that follows it.
    assert(printedText(diffOut(textRoot("e\u0007\u0301"))) == "e\u0301")

  // Hebrew, Arabic, Thai and Devanagari words with their widths.
  private val marked = List(
    "\u05e9\u05b8\u05c1\u05dc\u05d5\u05b9\u05dd"       -> 4,
    "\u0645\u064f\u062d\u064e\u0645\u0651\u064e\u062f" -> 4,
    "\u0e17\u0e35\u0e48\u0e19\u0e35\u0e48"             -> 2,
    "\u0939\u093f\u0928\u094d\u0926\u0940"             -> 5
  )

  test("text after a word with combining marks is drawn in the next column"):
    marked.foreach { (word, cells) =>
      val row = AnsiRenderer.buildFrame(RootNode(10, 1, List(text(1, word), text(cells + 1, "|")), None)).cells(0)
      assert(row.take(cells).map(_.glyph).mkString == word)
      assert(row(cells).glyph == "|")
      val inline   = RootNode(10, 1, List(text(1, word + "|")), None)
      val terminal = new TerminalEmulator(10, 1)
      terminal.write(diffOut(inline))
      assert(terminal.rowText(1) == word + "|" + " " * (9 - cells))
    }

  test("a symbol in its emoji form takes two cells, and the text after it follows"):
    List("\ud83d\udda5\ufe0f", "\u26a0\ufe0f", "1\ufe0f\u20e3").foreach { symbol =>
      val root = RootNode(6, 1, List(text(1, "a" + symbol + "|")), None)
      val row  = AnsiRenderer.buildFrame(root).cells(0)
      assert(row.map(_.glyph).toList == List("a", symbol, "", "|", " ", " "))
      assert(row.map(_.width).toList == List(1, 2, 0, 1, 1, 1))
      val terminal = new TerminalEmulator(6, 1)
      terminal.write(diffOut(root))
      assert(terminal.screen(0).map(_.glyph) == Vector("a", symbol, "", "|", " ", " "))

      val input: InputNode =
        InputNode(XCoord(1), YCoord(1), symbol + "b", Style(), cursor = symbol.length, lineWidth = 6)
      assert(AnsiRenderer.buildFrame(RootNode(6, 1, Nil, Some(input))).cursor.map(_.x.value).contains(3))
    }

  test("a symbol in its emoji form fits the last two columns, and is blank when cut by the edge"):
    val symbol = "\u26a0\ufe0f"
    def onGrid(before: String) =
      RootNode(4, 1, Nil, None, overlays = List(overlay(1, 4, text(1, before + symbol))))
    assert(cellText(onGrid("ab")) == "ab" + symbol + "_")
    assert(cellText(onGrid("abc")) == "abc ")
    val terminal = new TerminalEmulator(4, 1)
    terminal.write(diffOut(onGrid("ab")))
    assert(terminal.rowText(1) == "ab" + symbol && terminal.wraps == 0)

  test("the input cursor counts the cells of a word with combining marks"):
    marked.foreach { (word, cells) =>
      val input = InputNode(XCoord(1), YCoord(1), "> " + word, Style(), lineWidth = 12, prefixLength = 2)
      assert(AnsiRenderer.buildFrame(RootNode(12, 1, Nil, Some(input))).cursor.map(_.x.value).contains(3 + cells))
    }

  test("marks of a glyph scrolled out of the input do not join the prefix"):
    val letter           = "\u05e9\u05b8" // one cell
    val input: InputNode = InputNode(XCoord(1), YCoord(1), "> " + letter * 8, Style(), lineWidth = 6, prefixLength = 2)
    val frame            = AnsiRenderer.buildFrame(RootNode(6, 1, Nil, Some(input)))
    assert(frame.cells(0).map(_.glyph).toList == List(">", " ") ++ List.fill(4)(letter))

    // A cursor set between a letter and its mark, at the scroll edge, stays right of the prefix.
    val inside: InputNode = input.copy(cursor = 2 + 2 * 5 + 1, lineWidth = 3)
    val narrow            = AnsiRenderer.buildFrame(RootNode(6, 1, Nil, Some(inside)))
    assert(narrow.cursor.map(_.x.value).contains(3))

  test("control characters in border glyphs and hand-built cells print as a space"):
    val chars = BorderChars('\u001b', '\u009b', '\n', '\u0000', '\t', '\r')
    val box   = BoxNode(XCoord(1), YCoord(1), 3, 3, Nil, Style(border = true, fg = Color.Red), chars)
    val root  = RootNode(3, 3, List(box), None)
    assert(printedText(diffOut(root)) == " " * 8)

    val cells = Array(
      Array(AnsiRenderer.RenderCell('\u001b', Style()), AnsiRenderer.RenderCell('x', Style(), 1, "x\u001b]0;t\u0007"))
    )
    val frame = AnsiRenderer.RenderFrame(2, 1, cells, None)
    assert(printedText(AnsiRenderer.diff(None, frame).ansi) == " x]0;t")

  // ---- wide glyphs cut in half ----

  private val under = Style(fg = Color.Red, bg = Color.Blue)

  private def text(x: Int, txt: String, style: Style = Style()): TextNode =
    TextNode(XCoord(x), YCoord(1), List(Text(txt, style)))

  private def overlay(x: Int, width: Int, children: VNode*): Overlay =
    Overlay(OverlayPosition.At(XCoord(x), YCoord(1)), width, 1, children.toList)

  /** The first row's glyphs, with `_` for a continuation cell. */
  private def cellText(root: RootNode): String =
    AnsiRenderer.buildFrame(root).cells(0).map(c => if c.width == 0 then "_" else c.renderedGlyph).mkString

  private def over(children: VNode*): RootNode =
    RootNode(6, 1, text(1, "界世中", under) :: children.toList, None)

  test("drawing over half of a wide glyph blanks the other half"):
    val box = BoxNode(XCoord(2), YCoord(1), 4, 1, Nil, Style(border = true))
    val inp = InputNode(XCoord(2), YCoord(1), "ab", Style(), lineWidth = 2)
    assert(cellText(over(text(3, "a"))) == "界_a 中_", "left half")
    assert(cellText(over(text(2, "a"))) == " a世_中_", "right half")
    assert(cellText(over(text(2, "ab"))) == " ab 中_", "a half of two glyphs")
    assert(cellText(over(text(2, "国"))) == " 国_ 中_", "shifted wide glyph")
    assert(cellText(over(text(3, "国"))) == "界_国_中_", "aligned wide glyph")
    assert(cellText(over(box)) == " ┌──┐ ", "box border")
    assert(cellText(over().copy(input = Some(inp))) == " ab 中_", "input line")
    assert(cellText(over().copy(overlays = List(overlay(2, 2)))) == "    中_", "overlay rectangle")

  test("the blanked half keeps the style of the glyph it came from"):
    val row = AnsiRenderer.buildFrame(over(text(2, "ab"))).cells(0)
    assert(row(0) == AnsiRenderer.RenderCell(' ', under, 1, " "))
    assert(row(3) == AnsiRenderer.RenderCell(' ', under, 1, " "))

  test("a combining mark attaches to the glyph that cut a wide one"):
    assert(cellText(over(text(2, "e\u0301"))) == " e\u0301世_中_")
    assert(cellText(over(text(2, "国\u0301"))) == " 国\u0301_ 中_")

  test("a wide glyph cut by the frame's edge becomes a blank and takes no combining mark"):
    val right = RootNode(4, 1, Nil, None, overlays = List(overlay(1, 4, text(1, "abc界\u0301x"))))
    assert(cellText(right) == "abc ")
    assert(cellText(RootNode(4, 1, List(text(0, "界\u0301ab")), None)) == " ab ")

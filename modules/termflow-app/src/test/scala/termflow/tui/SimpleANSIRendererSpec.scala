package termflow.tui

import org.scalatest.funsuite.AnyFunSuite

class SimpleANSIRendererSpec extends AnyFunSuite:

  private def buildFrame(): AnsiRenderer.RenderFrame =
    AnsiRenderer.buildFrame(
      RootNode(
        width = 20,
        height = 5,
        children = List(TextNode(XCoord(1), YCoord(1), List(Text("hello", Style())))),
        input = None
      )
    )

  test("formatErrorBanner formats every TermFlowError variant"):
    assert(SimpleANSIRenderer.formatErrorBanner(TermFlowError.Validation("bad")) == "Invalid input: bad")
    assert(SimpleANSIRenderer.formatErrorBanner(TermFlowError.ConfigError("nope")) == "Config error: nope")
    assert(SimpleANSIRenderer.formatErrorBanner(TermFlowError.Unexpected("boom", None)) == "Error: boom")
    assert(SimpleANSIRenderer.formatErrorBanner(TermFlowError.CommandError(":foo")) == "Unrecognised command: :foo")
    assert(SimpleANSIRenderer.formatErrorBanner(TermFlowError.UnknownApp("counter")) == "Unknown app: counter")
    assert(SimpleANSIRenderer.formatErrorBanner(TermFlowError.ModelNotFound) == "Model not found")

  test("overlayErrorBanner stamps a red bold banner across the top row"):
    val frame   = buildFrame()
    val overlay = SimpleANSIRenderer.overlayErrorBanner(frame, TermFlowError.Validation("oops"))

    val rowText = overlay.cells(0).map(_.ch).mkString
    assert(rowText.startsWith(" Invalid input: oops"))
    assert(rowText.length == frame.width)

    val first = overlay.cells(0)(1)
    assert(first.style.bold)
    assert(first.style.fg == Color.White)
    assert(first.style.bg == Color.Red)

  test("overlayErrorBanner truncates messages that overflow the width"):
    val frame   = buildFrame() // width = 20, banner budget = 18
    val long    = "x" * 50
    val overlay = SimpleANSIRenderer.overlayErrorBanner(frame, TermFlowError.Unexpected(long, None))
    val rowText = overlay.cells(0).map(_.ch).mkString
    assert(rowText.length == 20)
    assert(rowText.endsWith("…"))

  test("the error banner drops control characters from the message"):
    val err     = TermFlowError.Unexpected("a\u001b]0;t\u0007\r\n\t\u0000\u007f\u009bb", None)
    val overlay = SimpleANSIRenderer.overlayErrorBanner(buildFrame(), err)
    assert(SimpleANSIRenderer.formatErrorBanner(err) == "Error: a]0;t b")
    assert(overlay.cells(0).map(_.ch).mkString == " Error: a]0;t b".padTo(20, ' '))

  test("the error banner turns each run of line breaks and tabs into one space"):
    val err = TermFlowError.Unexpected("first\r\n\tsecond\nthird\tfourth", None)
    assert(SimpleANSIRenderer.formatErrorBanner(err) == "Error: first second third fourth")

  test("overlayErrorBanner is a no-op for zero-sized frames"):
    val empty = AnsiRenderer.RenderFrame(width = 0, height = 0, cells = Array.empty, cursor = None)
    val out   = SimpleANSIRenderer.overlayErrorBanner(empty, TermFlowError.Validation("x"))
    assert(out eq empty)

  test("overlayErrorBanner does not mutate the input frame"):
    val frame  = buildFrame()
    val before = frame.cells(0).map(_.ch).mkString
    val _      = SimpleANSIRenderer.overlayErrorBanner(frame, TermFlowError.Validation("x"))
    assert(frame.cells(0).map(_.ch).mkString == before)

  // ---- render() integration ----

  import java.io.Reader
  import java.io.StringReader
  import java.io.StringWriter
  import java.nio.file.Path

  private def metrics(enabled: Boolean): RenderMetrics =
    val cfg = MetricsConfig(enabled = enabled)
    val log = FrameworkLog(LoggingConfig(LogPath(Path.of("target", "termflow-renderer-spec.log"))))
    new RenderMetrics(cfg, log)

  private def newBackend(columns: Int = 30, rows: Int = 10): TerminalBackend =
    new TerminalBackend:
      val out                     = new StringWriter()
      override def reader: Reader = new StringReader("")
      override def writer         = out
      override def width: Int     = columns
      override def height: Int    = rows
      override def close(): Unit  = ()

  test("render writes ANSI for the first frame and records metrics when enabled"):
    val r       = SimpleANSIRenderer()
    val backend = newBackend()
    val m       = metrics(enabled = true)
    val root = RootNode(
      width = 10,
      height = 3,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("hello", Style())))),
      input = None
    )
    r.render(root, err = None, terminal = backend, renderMetrics = m)
    val first = backend.writer.asInstanceOf[StringWriter].toString
    assert(first.contains("hello"))
    assert(m.isEnabled)

  test("render emits the error banner text when the runtime supplies an err"):
    val r       = SimpleANSIRenderer()
    val backend = newBackend()
    val m       = metrics(enabled = false)
    val root = RootNode(
      width = 30,
      height = 3,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("hi", Style())))),
      input = None
    )
    r.render(root, err = Some(TermFlowError.Validation("nope")), terminal = backend, renderMetrics = m)
    val out = backend.writer.asInstanceOf[StringWriter].toString
    assert(out.contains("Invalid input: nope"))

  test("an identical second render emits no further ANSI"):
    val r       = SimpleANSIRenderer()
    val backend = newBackend()
    val m       = metrics(enabled = false)
    val root = RootNode(
      width = 10,
      height = 3,
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("steady", Style())))),
      input = None
    )
    r.render(root, None, backend, m)
    val before = backend.writer.asInstanceOf[StringWriter].toString.length
    r.render(root, None, backend, m)
    val after = backend.writer.asInstanceOf[StringWriter].toString.length
    assert(after == before)

  test("a frame resize forces a full repaint with clear-screen + home-cursor"):
    val r       = SimpleANSIRenderer()
    val backend = newBackend()
    val m       = metrics(enabled = false)
    val first   = RootNode(width = 10, height = 3, children = Nil, input = None)
    val second  = RootNode(width = 18, height = 6, children = Nil, input = None)
    r.render(first, None, backend, m)
    val asWriter = backend.writer.asInstanceOf[StringWriter]
    asWriter.getBuffer.setLength(0)
    r.render(second, None, backend, m)
    val out = asWriter.toString
    assert(out.contains(ANSI.clearScreen))
    assert(out.contains(ANSI.homeCursor))

  private def captureRendererOut(
    renderer: TuiRenderer,
    root: RootNode,
    columns: Int = 30,
    rows: Int = 10,
    err: Option[TermFlowError] = None
  ): String =
    val backend = newBackend(columns, rows)
    renderer.render(root, err, backend, metrics(enabled = false))
    backend.writer.asInstanceOf[StringWriter].toString

  /** Like a real terminal, soft-wraps past the last column and keeps the cursor on screen. */
  final private class VirtualScreen(width: Int, height: Int):
    private val rows   = Array.fill(height, width)(' ')
    private var cursor = Coord(XCoord(1), YCoord(1))

    def rowText(row: Int): String =
      rows(row - 1).mkString

    def applyAnsi(ansi: String): Unit =
      var i = 0
      while i < ansi.length do
        if ansi.charAt(i) == '\u001b' && i + 1 < ansi.length && ansi.charAt(i + 1) == '[' then
          val commandStart = i + 2
          var j            = commandStart
          while j < ansi.length && !ansi.charAt(j).isLetter do j += 1
          if j < ansi.length then
            val params  = ansi.substring(commandStart, j)
            val command = ansi.charAt(j)
            command match
              case 'H' =>
                val parts = params.split(";", -1)
                val row   = parts.headOption.filter(_.nonEmpty).map(_.toInt).getOrElse(1)
                val col   = parts.lift(1).filter(_.nonEmpty).map(_.toInt).getOrElse(1)
                cursor = Coord(XCoord(math.min(col, width)), YCoord(math.min(row, height)))
              case 'K' if params == "2" =>
                java.util.Arrays.fill(rows(cursor.y.value - 1), ' ')
                cursor = Coord(XCoord(1), cursor.y)
              case 'K' if params.isEmpty =>
                java.util.Arrays.fill(rows(cursor.y.value - 1), cursor.x.value - 1, width, ' ')
              case 'm' =>
                ()
              case _ =>
                ()
            i = j + 1
          else i += 1
        else
          val cells = WCWidth.charWidth(ansi.charAt(i))
          if cursor.x.value + cells - 1 > width then
            cursor = Coord(XCoord(1), YCoord(math.min(cursor.y.value + 1, height)))
          rows(cursor.y.value - 1)(cursor.x.value - 1) = ansi.charAt(i)
          cursor = Coord(cursor.x + cells, cursor.y)
          i += 1

  test("moving left inside a scrolled input keeps the trailing suffix visible"):
    val renderer = SimpleANSIRenderer()
    val first = RootNode(
      width = 6,
      height = 3,
      children = Nil,
      input = Some(InputNode(XCoord(1), YCoord(2), "abcdefghi", Style(), cursor = 9, lineWidth = 6))
    )
    val second = RootNode(
      width = 6,
      height = 3,
      children = Nil,
      input = Some(InputNode(XCoord(1), YCoord(2), "abcdefghi", Style(), cursor = 6, lineWidth = 6))
    )

    val screen = new VirtualScreen(width = 6, height = 3)

    screen.applyAnsi(captureRendererOut(renderer, first))
    screen.applyAnsi(captureRendererOut(renderer, second))

    assert(screen.rowText(2).contains("ghi"))

  test("SimpleANSIRenderer does not emit a full-screen clear when only the prompt cursor moves"):
    val renderer = SimpleANSIRenderer()
    val first = RootNode(
      width = 20,
      height = 5,
      children = Nil,
      input = Some(InputNode(XCoord(2), YCoord(4), ">> hello", Style(), cursor = 8, lineWidth = 10, prefixLength = 3))
    )
    val second = RootNode(
      width = 20,
      height = 5,
      children = Nil,
      input = Some(InputNode(XCoord(2), YCoord(4), ">> hello", Style(), cursor = 5, lineWidth = 10, prefixLength = 3))
    )

    captureRendererOut(renderer, first)
    val secondOut = captureRendererOut(renderer, second)
    assert(secondOut.nonEmpty)
    assert(!secondOut.contains(ANSI.clearScreen))
    assert(!secondOut.contains(ANSI.homeCursor))

  test("SimpleANSIRenderer clears the screen for the first frame and a requested repaint, not when many rows change"):
    val renderer = SimpleANSIRenderer()
    val first = RootNode(
      width = 20,
      height = 8,
      children = List.tabulate(2)(row => TextNode(XCoord(1), YCoord(row + 1), List(Text(s"row-$row", Style())))),
      input = None
    )
    val second = RootNode(
      width = 20,
      height = 8,
      children = List.tabulate(7)(row => TextNode(XCoord(1), YCoord(row + 1), List(Text(s"changed-$row", Style())))),
      input = None
    )

    val clear = ANSI.clearScreen + ANSI.homeCursor
    assert(captureRendererOut(renderer, first).startsWith(clear))
    val secondOut = captureRendererOut(renderer, second)
    assert(secondOut.contains("changed-6"))
    assert(!secondOut.contains(ANSI.clearScreen))
    renderer.requestRepaint()
    assert(captureRendererOut(renderer, second).startsWith(clear))

  // ---- clipping to the terminal ----

  private def rowsRoot(width: Int, height: Int, input: Option[InputNode], rows: String*): RootNode =
    RootNode(
      width,
      height,
      children = rows.toList.zipWithIndex.map { case (text, i) =>
        TextNode(XCoord(1), YCoord(i + 1), List(Text(text, Style())))
      },
      input = input
    )

  test("a row wider than the terminal is clipped and leaves the next row intact"):
    val renderer = SimpleANSIRenderer()
    val screen   = new VirtualScreen(width = 10, height = 3)
    screen.applyAnsi(captureRendererOut(renderer, rowsRoot(10, 3, None, "0123456789-----", "second"), 10, 3))
    screen.applyAnsi(captureRendererOut(renderer, rowsRoot(10, 3, None, "abcdefghijKLMNO", "second"), 10, 3))
    assert(screen.rowText(1) == "abcdefghij")
    assert(screen.rowText(2) == "second    ")

  test("rows below the last terminal line are not drawn"):
    val renderer = SimpleANSIRenderer()
    val screen   = new VirtualScreen(width = 10, height = 2)
    screen.applyAnsi(captureRendererOut(renderer, rowsRoot(10, 4, None, "one", "two", "three", "four"), 10, 2))
    assert(screen.rowText(1) == "one       ")
    assert(screen.rowText(2) == "two       ")

  test("a wide glyph cut by the right edge becomes a blank"):
    val screen = new VirtualScreen(width = 5, height = 2)
    screen.applyAnsi(captureRendererOut(SimpleANSIRenderer(), rowsRoot(5, 2, None, "abcd界"), 5, 2))
    assert(screen.rowText(1) == "abcd ")
    assert(screen.rowText(2) == "     ")

  test("a wide glyph overflowing a root as wide as the terminal becomes a blank"):
    val overlay = Overlay(
      width = 5,
      height = 1,
      position = OverlayPosition.At(XCoord(1), YCoord(1)),
      children = List(TextNode(XCoord(1), YCoord(1), List(Text("abcd界", Style()))))
    )
    val root   = rowsRoot(5, 2, None).copy(overlays = List(overlay))
    val screen = new VirtualScreen(width = 5, height = 2)
    screen.applyAnsi(captureRendererOut(SimpleANSIRenderer(), root, 5, 2))
    assert(screen.rowText(1) == "abcd ")
    assert(screen.rowText(2) == "     ")

  test("the cursor stays inside the terminal"):
    val input: InputNode = InputNode(XCoord(15), YCoord(4), "ab", Style(), cursor = 2)
    val out              = captureRendererOut(SimpleANSIRenderer(), rowsRoot(20, 5, Some(input)), 10, 3)
    assert(out.endsWith(AnsiRenderer.moveTo(XCoord(10), YCoord(3))))

  test("the error banner is truncated to the terminal width, counting wide characters as two"):
    val screen = new VirtualScreen(width = 10, height = 2)
    val err    = Some(TermFlowError.CommandError("x" * 30))
    screen.applyAnsi(captureRendererOut(SimpleANSIRenderer(), rowsRoot(30, 2, None, "", "next"), 10, 2, err))
    assert(screen.rowText(1) == " Unrecogn…")
    assert(screen.rowText(2) == "next      ")

    val wide =
      SimpleANSIRenderer.overlayErrorBanner(buildFrame(), TermFlowError.Unexpected("界" * 10, None)).cells(0)
    assert(wide.map(_.width).sum <= 20)
    assert(wide.filter(_.width != 0).map(_.renderedGlyph).mkString == " Error: 界界界界界… ")

  test("a terminal that reports no size is not clipped"):
    val out = captureRendererOut(SimpleANSIRenderer(), rowsRoot(5, 1, None, "abcdefgh", "second"), 0, -1)
    assert(out.contains("abcdefgh"))
    assert(out.contains("second"))

  test("short text or an overlay at any offset over mixed glyphs lands in its own columns"):
    val width = 8
    // Every row of narrow and wide glyphs that exactly fills the width.
    def fill(cells: Int): List[String] =
      if cells == 0 then List("")
      else fill(cells - 1).map("a" + _) ++ (if cells > 1 then fill(cells - 2).map("界" + _) else Nil)

    for
      base   <- fill(width)
      over   <- List("x", "国", "xy", "x国", "国x", "国国")
      offset <- 0 to width
      asText <- List(true, false)
    do
      val hint  = s"$over at $offset over $base, text: $asText"
      val node  = TextNode(XCoord(if asText then offset else 1), YCoord(1), List(Text(over, Style(bold = true))))
      val plain = rowsRoot(width, 1, None, base)
      // The clip to the first `width` columns matches what the renderer does when text widens the frame.
      val covered =
        if asText then plain.copy(children = plain.children :+ node)
        else
          val at = OverlayPosition.At(XCoord(offset), YCoord(1))
          plain.copy(overlays = List(Overlay(at, WCWidth.stringWidth(over), 1, List(node))))

      val cells = AnsiRenderer.buildFrame(covered).cells(0)
      cells.indices.foreach { i =>
        if cells(i).width == 2 then assert(cells.lift(i + 1).exists(_.width == 0), hint)
        if cells(i).width == 0 then assert(cells.lift(i - 1).exists(_.width == 2), hint)
      }

      // Cover the row and uncover it again: both diffs must leave exactly the frame's cells on screen.
      val renderer = SimpleANSIRenderer()
      val screen   = new VirtualScreen(width, height = 2)
      List(plain, covered, plain).foreach { root =>
        val frame    = AnsiRenderer.buildFrame(root).cells(0)
        val expected = frame.take(width).map(_.ch)
        if frame.length > width && frame(width).width == 0 then expected(width - 1) = ' '
        screen.applyAnsi(captureRendererOut(renderer, root, width, 2))
        assert(screen.rowText(1) == expected.mkString, hint)
        assert(screen.rowText(2) == " " * width, hint)
      }

  test("the cost of a very long line depends on the terminal size, not on the text"):
    val threads = java.lang.management.ManagementFactory.getThreadMXBean.asInstanceOf[com.sun.management.ThreadMXBean]
    val root    = rowsRoot(200, 50, None, "x" * 1_000_000)
    val before  = threads.getCurrentThreadAllocatedBytes
    captureRendererOut(SimpleANSIRenderer(), root, 200, 50)
    val allocated = threads.getCurrentThreadAllocatedBytes - before
    assert(allocated < 20_000_000L)

  test("a combining mark on the last visible column is kept when the text goes on"):
    val out = captureRendererOut(SimpleANSIRenderer(), rowsRoot(3, 1, None, "abe\u0301fgh"), 3, 1)
    assert(out.contains("abe\u0301"))
    assert(!out.contains("f"))

  test("the terminal cursor is hidden while the frame has none"):
    val renderer             = SimpleANSIRenderer()
    val input: InputNode     = InputNode(XCoord(1), YCoord(1), "ab", Style())
    def draw(root: RootNode) = captureRendererOut(renderer, root)
    val without              = rowsRoot(10, 2, None, "text")
    val withInput            = rowsRoot(10, 2, Some(input))

    val first = draw(without)
    assert(first.contains(ANSI.hideCursor) && !first.contains(ANSI.showCursor))
    val changed = draw(rowsRoot(10, 2, None, "more"))
    assert(!changed.contains(ANSI.hideCursor) && !changed.contains(ANSI.showCursor))
    assert(draw(withInput).contains(ANSI.showCursor))
    assert(draw(without).contains(ANSI.hideCursor))

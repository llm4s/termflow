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
    assert(SimpleANSIRenderer.formatErrorBanner(err) == "Error: a]0;tb")
    assert(overlay.cells(0).map(_.ch).mkString == " Error: a]0;tb".padTo(20, ' '))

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

  private def newBackend(): TerminalBackend =
    new TerminalBackend:
      val out                     = new StringWriter()
      override def reader: Reader = new StringReader("")
      override def writer         = out
      override def width: Int     = 30
      override def height: Int    = 10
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

  private def captureRendererOut(renderer: TuiRenderer, root: RootNode): String =
    val backend = newBackend()
    renderer.render(root, None, backend, metrics(enabled = false))
    backend.writer.asInstanceOf[StringWriter].toString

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
                cursor = Coord(XCoord(col), YCoord(row))
              case 'K' if params == "2" =>
                java.util.Arrays.fill(rows(cursor.y.value - 1), ' ')
                cursor = Coord(XCoord(1), cursor.y)
              case 'm' =>
                ()
              case _ =>
                ()
            i = j + 1
          else i += 1
        else
          val x = cursor.x.value - 1
          val y = cursor.y.value - 1
          if y >= 0 && y < height && x >= 0 && x < width then rows(y)(x) = ansi.charAt(i)
          cursor = Coord(cursor.x + 1, cursor.y)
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

  test("SimpleANSIRenderer falls back to a full repaint when many rows change"):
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

    captureRendererOut(renderer, first)
    val secondOut = captureRendererOut(renderer, second)
    assert(secondOut.contains(ANSI.clearScreen))
    assert(secondOut.contains(ANSI.homeCursor))

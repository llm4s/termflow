package termflow.tui

import org.scalacheck.Gen
import org.scalatest.funsuite.AnyFunSuite
import org.scalatestplus.scalacheck.ScalaCheckPropertyChecks
import termflow.tui.AnsiRenderer.{ RenderFrame, moveTo }

/** Checks that a diff leaves the screen a full repaint would, and that it stays small. */
class AnsiDiffSpec extends AnyFunSuite with ScalaCheckPropertyChecks:

  implicit override val generatorDrivenConfig: PropertyCheckConfiguration =
    PropertyCheckConfiguration(minSuccessful = 2000)

  private val Columns = 12
  private val Rows    = 4
  private val reset   = "\u001b[0m"

  /** Text at a 1-based position; what does not fit the frame is cut. */
  final private case class Draw(x: Int, y: Int, text: String, style: Style)
  final private case class Scene(width: Int, height: Int, draws: List[Draw], input: Option[Draw])

  private def frameOf(scene: Scene): RenderFrame =
    import scene.*
    def fits(d: Draw) = d.x <= width && d.y <= height
    val texts = draws.filter(fits).map { d =>
      TextNode(XCoord(d.x), YCoord(d.y), List(Text(WCWidth.clipToCells(d.text, width - d.x + 1), d.style)))
    }
    val prompt = input.filter(fits).map(d => InputNode(XCoord(d.x), YCoord(d.y), d.text, d.style, lineWidth = 5))
    AnsiRenderer.buildFrame(RootNode(width, height, texts, prompt))

  private val plainGlyphs   = List("a", "b", " ", " ", "│", "█")
  private val unusualGlyphs = List("界", "😀", "→", "é")
  private val joinedGlyphs = List(
    "e\u0301",
    "❤\ufe0f",
    "1\ufe0f\u20e3",
    "👨\u200d💻",
    "\u05e9\u05b8\u05c1",       // Hebrew letter with two points
    "\u0928\u094d\u0926\u0940", // Devanagari cluster with a spacing vowel
    "\u1112\u1161\u11ab"        // Hangul syllable from three jamo
  )

  private val genStyle: Gen[Style] = Gen.oneOf(
    Style(),
    Style(),
    Style(bg = Color.Red),
    Style(reverse = true),
    Style(fg = Color.Rgb(1, 2, 3), bold = true, underline = true)
  )

  private def genDraw(glyphs: List[String]): Gen[Draw] =
    for
      x     <- Gen.choose(1, Columns)
      y     <- Gen.choose(1, Rows)
      n     <- Gen.oneOf(1, 2, 5, Columns)
      text  <- Gen.listOfN(n, Gen.oneOf(glyphs))
      style <- genStyle
    yield Draw(x, y, text.mkString, style)

  /** The next scene: mostly a small change, so most of the screen has to survive the update. */
  private def genNext(scene: Scene, glyphs: List[String]): Gen[Scene] = Gen.frequency(
    6 -> genDraw(glyphs).map(d => scene.copy(draws = scene.draws :+ d)),
    3 -> Gen.choose(0, scene.draws.size).map(i => scene.copy(draws = scene.draws.patch(i, Nil, 1))),
    2 -> Gen.option(genDraw(glyphs)).map(in => scene.copy(input = in)),
    1 -> Gen.zip(Gen.choose(1, Columns), Gen.choose(1, Rows)).map((w, h) => scene.copy(width = w, height = h)),
    1 -> Gen.listOfN(5, genDraw(glyphs)).map(ds => scene.copy(draws = ds))
  )

  private def genScenes(unusual: List[String]): Gen[List[Scene]] =
    for
      glyphs <- Gen.oneOf(plainGlyphs, plainGlyphs ++ unusual)
      draws  <- Gen.listOfN(5, genDraw(glyphs))
      first = Scene(Columns, Rows, draws, None)
      scenes <- (1 to 6).foldLeft(Gen.const(List(first))) { (acc, _) =>
        acc.flatMap(done => genNext(done.head, glyphs).map(_ :: done))
      }
    yield scenes.reverse

  /** Draw the scenes one after the other and compare each screen with a full repaint on a new terminal. */
  private def checkAgainstFullRepaint(unusual: List[String], widthOf: Int => Int): Unit =
    forAll(genScenes(unusual)) { scenes =>
      val terminal = new TerminalEmulator(Columns, Rows, widthOf)
      scenes.map(frameOf).foldLeft(Option.empty[RenderFrame]) { (prev, frame) =>
        val full = new TerminalEmulator(Columns, Rows, widthOf)
        full.write(AnsiRenderer.diff(None, frame, ColorDepth.Truecolor).ansi)
        terminal.write(AnsiRenderer.diff(prev, frame, ColorDepth.Truecolor).ansi)
        assert(terminal.screen == full.screen)
        frame.cursor.foreach(c => assert(terminal.cursor == c))
        assert(terminal.wraps == 0 && full.wraps == 0)
        Some(frame)
      }: Unit
    }

  test("a diff leaves the same screen as a full repaint"):
    checkAgainstFullRepaint(unusualGlyphs ++ joinedGlyphs, WCWidth.codePointWidth)

  test("a diff leaves the same screen as a full repaint when the terminal disagrees about widths"):
    checkAgainstFullRepaint(
      unusualGlyphs,
      {
        case '→' | 'é' => 2
        case 0x1f600   => 1
        case cp        => WCWidth.codePointWidth(cp)
      }
    )

  // ---- size and shape of the output ----

  private def row(text: String, width: Int, style: Style = Style()): RenderFrame =
    frameOf(Scene(width, 1, List(Draw(1, 1, text, style)), None))

  private def rowDiff(before: String, after: String, width: Int = 60, style: Style = Style()): String =
    AnsiRenderer.diff(Some(row(before, width, style)), row(after, width, style)).ansi

  private def at(x: Int): String = moveTo(XCoord(x), YCoord(1))

  test("one changed character costs the same at any width"):
    List(20, 80, 400).foreach { width =>
      val text = "a" * width
      assert(rowDiff(text, text.updated(4, 'X'), width) == s"${at(5)}${reset}X$reset")
    }

  test("cells that become blank are overwritten, or erased to the end of the line when that is shorter"):
    assert(rowDiff("abc def", "abc") == s"${at(5)}$reset   $reset")
    assert(rowDiff("abcdefgh", "abc") == s"${at(4)}$reset\u001b[K$reset")
    assert(rowDiff("abcdefgh", "abc    h") == s"${at(4)}$reset    $reset")

  test("erasing after styled text drops its background first"):
    val red    = Style(bg = Color.Red)
    val ansi   = rowDiff("abcdefgh", "xy", style = red)
    val screen = new TerminalEmulator(60, 1)
    screen.write(ansi)
    assert(ansi == s"${at(1)}$reset\u001b[41mxy$reset\u001b[K$reset")
    assert(screen.screen(0)(2).sgr.isEmpty)

  test("runs with a gap shorter than a cursor move are merged"):
    assert(rowDiff("abcdefgh", "XbcdeXgh") == s"${at(1)}${reset}XbcdeX$reset")
    assert(rowDiff("abcdefghij", "XbcdefghXj") == s"${at(1)}${reset}X${at(9)}X$reset")
    // Box-drawing characters take three bytes each.
    assert(rowDiff("a││c", "X││X") == s"${at(1)}${reset}X${at(4)}X$reset")

  test("a row with an unusual glyph is redrawn whole, without wrapping"):
    List("界", "→", "é", "e\u0301", "❤\ufe0f").foreach { glyph =>
      val whole = s"\u001b[?7l${at(1)}\u001b[2K${at(1)}${reset}ab$glyph$reset\u001b[?7h"
      assert(rowDiff(s"xb$glyph", s"ab$glyph") == whole)
      assert(rowDiff(s"ab$glyph", "ab") == s"${at(1)}\u001b[2K${at(1)}${reset}ab$reset")
    }

  test("a combining mark stays on the glyph in the last columns"):
    List("abe\u0301", "a界\u0301").foreach { text =>
      val terminal = new TerminalEmulator(3, 1)
      terminal.write(rowDiff("abc", text, width = 3))
      assert(terminal.rowText(1) == text)
    }

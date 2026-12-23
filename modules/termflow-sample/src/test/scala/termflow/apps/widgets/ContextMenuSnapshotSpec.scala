package termflow.apps.widgets

import org.scalatest.funsuite.AnyFunSuite
import termflow.testkit.GoldenSupport
import termflow.tui.*
import termflow.tui.TuiPrelude.*
import termflow.tui.widgets.ContextMenu

class ContextMenuSnapshotSpec extends AnyFunSuite with GoldenSupport:

  /** A menu beside an `@`, on a page filled with dots. */
  private def assertMenu(name: String, width: Int, height: Int, col: Int, row: Int): Unit =
    given Theme = Theme.dark
    val dots    = (1 to height).toList.map(y => TextNode(1.x, y.y, List("." * width).map(_.text)))
    val anchor  = TextNode(col.x, row.y, List("@".text))
    val menu    = ContextMenu.State.of(Vector("Cut", "Copy", "貼り付け"), Rect(col, row, 1, 1))
    val root    = RootNode(width, height, dots :+ anchor, None, overlays = List(ContextMenu.view(menu)))
    assertGoldenFrame(AnsiRenderer.buildFrame(root), name)

  test("opens below its anchor"):
    assertMenu("below", 30, 10, col = 5, row = 2)

  test("flips above and to the left in the bottom right corner"):
    assertMenu("flipped", 30, 10, col = 30, row = 10)

  test("is moved onto the screen when no side has room"):
    assertMenu("clamped", 16, 7, col = 8, row = 4)

  test("is cut off when it is larger than the screen"):
    assertMenu("larger-than-screen", 8, 4, col = 4, row = 2)

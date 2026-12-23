package termflow.tui

import org.scalatest.funsuite.AnyFunSuite
import termflow.tui.ScreenPrelude.*

class SemanticSpec extends AnyFunSuite:

  private val save   = Semantic(Role.Button, "Save")
  private val cancel = Semantic(Role.Button, "Cancel")
  private val name   = Semantic(Role.TextField, "Name", Some("x"))

  private def text(s: Semantic): TextNode   = TextNode(1.x, 1.y, List("t".text), Some(s))
  private def input(s: Semantic): InputNode = InputNode(1.x, 1.y, "x", Style(), semantic = Some(s))
  private def overlay(capture: InputCapture, s: Semantic): Overlay =
    Overlay(OverlayPosition.Centered, 10, 3, List(text(s)), inputCapture = capture)

  test("moving a node keeps its semantic, also inside a box"):
    val box   = BoxNode(1.x, 1.y, 9, 3, List(text(save), input(name)), semantic = Some(Semantic(Role.Dialog)))
    val moved = Layout.translate(box, 5, 5)
    assert(moved != box)
    assert(moved.semantic.contains(Semantic(Role.Dialog)))
    assert(
      Semantic.of(RootNode(20, 20, List(moved), None)) ==
        List(Semantic(Role.Dialog, children = List(save, name)))
    )

  test("semantics survive a layout resolved by the renderer, including Fill, Zone and Grid"):
    val list = Semantic(Role.List)
    val layout = Layout.Column(
      1,
      List(
        Layout.row(gap = 2)(text(save), text(cancel)),
        Layout.Fill(Layout.zone("list", BoxNode(1.x, 1.y, 1, 1, Nil, semantic = Some(list)))),
        Layout.border(top = Layout.grid(2)(input(name)))
      )
    )
    assert(Semantic.of(layout.toBudgetedRootNode(40, 20)) == List(save, cancel, list, name))

  test("children, input and non-modal overlays all count"):
    val root = RootNode(20, 10, List(text(save)), Some(input(name)), List(overlay(InputCapture.None, cancel)))
    assert(Semantic.of(root) == List(save, name, cancel))

  test("only the topmost modal overlay counts while one is open"):
    val dialog = overlay(InputCapture.Modal, cancel).copy(input = Some(input(name)))
    val root = RootNode(
      20,
      10,
      List(text(save)),
      None,
      List(overlay(InputCapture.Modal, save), dialog, overlay(InputCapture.None, save))
    )
    assert(Semantic.of(root) == List(cancel, name))

  test("labelled names an unnamed element, looks inside plain boxes and keeps existing labels"):
    val unnamed = Semantic(Role.TextField)
    val box     = BoxNode(1.x, 1.y, 9, 3, List(text(unnamed), text(save)))
    assert(input(unnamed).labelled("Bio").semantic.contains(unnamed.copy(label = "Bio")))
    assert(
      Semantic.of(RootNode(20, 10, List(box.labelled("Bio")), None)) == List(unnamed.copy(label = "Bio"), save)
    )
    assert(TextNode(1.x, 1.y, Nil).labelled("Bio").semantic.isEmpty)

  test("a semantic changes nothing on screen"):
    val plain = RootNode(20, 10, List(TextNode(1.x, 1.y, List("t".text))), None)
    assert(
      AnsiRenderer.buildFrame(plain).cells.map(_.toList).toList ==
        AnsiRenderer.buildFrame(plain.copy(children = List(text(save)))).cells.map(_.toList).toList
    )

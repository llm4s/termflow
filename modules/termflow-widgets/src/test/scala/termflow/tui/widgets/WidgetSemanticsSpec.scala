package termflow.tui.widgets

import org.scalatest.funsuite.AnyFunSuite
import termflow.tui.*
import termflow.tui.TuiPrelude.*

class WidgetSemanticsSpec extends AnyFunSuite:

  given Theme = Theme.dark

  private def semantics(nodes: VNode*): List[Semantic] = Semantic.of(RootNode(80, 24, nodes.toList, None))

  test("Button and CheckBox"):
    assert(semantics(Button("Save", focused = true)) == List(Semantic(Role.Button, "Save", focused = true)))
    assert(
      semantics(CheckBox("Wrap", checked = false), CheckBox("Beep", checked = true, focused = true)) == List(
        Semantic(Role.CheckBox, "Wrap", checked = Some(false)),
        Semantic(Role.CheckBox, "Beep", checked = Some(true), focused = true)
      )
    )

  test("TextField reports the whole text, and not the placeholder"):
    val long = "a long text that does not fit"
    List(true, false).foreach { focused =>
      assert(
        semantics(TextField.view(TextField.State.of(long), lineWidth = 5, focused = focused)) ==
          List(Semantic(Role.TextField, value = Some(long), focused = focused))
      )
    }
    assert(
      semantics(TextField.view(TextField.State.withPlaceholder("hint"))) ==
        List(Semantic(Role.TextField, value = Some("")))
    )

  test("MultiLineInput is one text field, also when scrolled"):
    val state = MultiLineInput.State.of("one\ntwo\nthree")
    (0 to 2).foreach { row =>
      assert(
        semantics(MultiLineInput.render(state.copy(cursorRow = row), width = 10, height = 2)*) ==
          List(Semantic(Role.TextField, value = Some("one\ntwo\nthree"), focused = true))
      )
    }

  test("an unfocused MultiLineInput draws no cursor and leaves the focus to another field"):
    val state = MultiLineInput.State.of("a line that is too wide")
    val nodes = MultiLineInput.render(state, width = 6, height = 2, focused = false)
    assert(nodes.collect { case t: TextNode => t.txt.map(_.txt).mkString } == List("a lin…"))
    assert(!nodes.collect { case t: TextNode => t.txt }.flatten.exists(_.style.reverse))
    val ids = Vector("name", "bio").map(FocusId(_))
    val rows = Vector(
      Form.Row(ids(0), "Name:", f => TextField.view(TextField.State.of("Al"), focused = f)),
      Form.Row(ids(1), "Bio:", f => BoxNode(1.x, 1.y, 6, 2, MultiLineInput.render(state, 6, 2, focused = f)))
    )
    val focus = FocusManager(ids, current = Some(ids(0)))
    assert(
      semantics(Form.column(rows, focus)*).map(s => (s.label, s.focused)) == List(("Name:", true), ("Bio:", false))
    )
    assert(semantics(Form.column(rows, focus.next)*).map(_.focused) == List(false, true))

  test("MultiLineInput renders a state without lines as one empty line"):
    val none = MultiLineInput.State(lines = Vector.empty)
    assert(
      semantics(MultiLineInput.render(none, 5, 2)*) == List(Semantic(Role.TextField, value = Some(""), focused = true))
    )

  test("ListView reports real positions and the total for the visible rows"):
    val state         = ListView.State.of((1 to 10).map(i => s"item $i").toVector, visibleRows = 3)
    val (scrolled, _) = ListView.handleKey(state, KeyDecoder.InputKey.End)(_ => None)
    def item(i: Int, selected: Boolean) =
      Semantic(Role.ListItem, s"item $i", selected = selected, position = Some((i, 10)))
    // Too narrow for the text: the label is still complete.
    assert(
      semantics(ListView.view(scrolled, lineWidth = 5)) ==
        List(Semantic(Role.List, children = List(item(8, false), item(9, false), item(10, true))))
    )

  test("ListView gives blank filler rows no semantic"):
    val short = ListView.State.of(Vector("only"), visibleRows = 3)
    assert(semantics(ListView.view(short, focused = true)).map(s => (s.focused, s.children.size)) == List((true, 1)))

  test("Form names fields after their row, and leaves widgets with their own label alone"):
    val ids = Vector("bio", "tasks", "agree", "save").map(FocusId(_))
    val rows = Vector(
      Form.Row(
        ids(0),
        "Bio:",
        _ => BoxNode(1.x, 1.y, 12, 4, MultiLineInput.render(MultiLineInput.State.empty, 10, 2, Coord(2.x, 2.y))),
        height = 4
      ),
      Form.Row(ids(1), "Tasks:", f => ListView.view(ListView.State.of(Vector("a")), focused = f)),
      Form.Row(ids(2), "Agree:", f => CheckBox("I accept", checked = true, focused = f)),
      Form.Row(ids(3), "", f => Button("Save", focused = f))
    )
    val found = semantics(Form.column(rows, FocusManager(ids, current = Some(ids(3))))*)
    assert(
      found.map(s => (s.role, s.label)) == List(
        Role.TextField -> "Bio:",
        Role.List      -> "Tasks:",
        Role.CheckBox  -> "I accept",
        Role.Button    -> "Save"
      )
    )
    assert(found.last.focused)

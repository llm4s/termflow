package termflow.tui.widgets

import org.scalatest.funsuite.AnyFunSuite
import termflow.tui.*

/** The cursor, the focus and the selection must show when no colour reaches the terminal. */
class NoColorSpec extends AnyFunSuite:

  private val reset = "\u001b[0m"

  private def emit(nodes: List[VNode], depth: ColorDepth, extendedStyles: Boolean): String =
    val root = RootNode(width = 20, height = 5, children = nodes, input = None)
    AnsiRenderer.diff(None, AnsiRenderer.buildFrame(root), depth, extendedStyles).ansi

  /** Each view that marks something by colours alone, with the text it must mark. */
  private def marked(using Theme): List[(String, List[VNode], String)] =
    val rows  = Vector("one", "two")
    val table = Table.State.of(Vector(Table.Column[String]("Name", 5, render = identity)), rows, visibleRows = 2)
    List(
      ("TextField", List(TextField.view(TextField.State("abc", 1), lineWidth = 4, focused = true)), "b"),
      ("TextField, at the end", List(TextField.view(TextField.State.of("abc"), lineWidth = 4, focused = true)), " "),
      ("MultiLineInput", MultiLineInput.render(MultiLineInput.State(Vector("abc"), cursorCol = 1), 4, 1), "b"),
      ("Table", List(Table.view(table, focused = true)), "one  "),
      ("Select", List(Select.view(Select.State.of(rows), lineWidth = 8, focused = true)), "▾ one   ")
    )

  // (case, theme, depth, extendedStyles, SGR codes expected on the marked text)
  private val terminals = List(
    ("NO_COLOR", Theme.dark, ColorDepth.Mono, true, "\u001b[7m"),
    ("mono theme", Theme.mono, ColorDepth.Truecolor, true, "\u001b[7m"),
    ("NO_COLOR, no extended styles", Theme.dark, ColorDepth.Mono, false, "\u001b[4m"),
    ("mono theme, no extended styles", Theme.mono, ColorDepth.Ansi8, false, "\u001b[4m"),
    ("dark theme", Theme.dark, ColorDepth.Ansi8, true, "\u001b[7m\u001b[34m\u001b[40m"),
    ("light theme", Theme.light, ColorDepth.Ansi8, true, "\u001b[7m\u001b[34m\u001b[47m"),
    ("dark theme, no extended styles", Theme.dark, ColorDepth.Ansi8, false, "\u001b[30m\u001b[44m")
  )

  terminals.foreach { case (name, theme, depth, extendedStyles, sgr) =>
    test(s"cursor and selection are marked: $name"):
      val unmarked = marked(using theme).collect {
        case (widget, nodes, text) if !emit(nodes, depth, extendedStyles).contains(s"$reset$sgr$text$reset") =>
          s"$widget: ${emit(nodes, depth, extendedStyles).replace("\u001b", "ESC")}"
      }
      assert(unmarked.isEmpty)
  }

  test("every focusable widget looks different when focused, without colour"):
    given Theme = Theme.dark
    given Tree.Children[String, String] with
      def id(node: String): String           = node
      def kids(node: String): Vector[String] = Vector.empty
    val items = Vector("one", "two")
    val menu  = MenuBar.State(Vector(MenuBar.Menu("File", Vector("Open"))))
    val views = List[(String, Boolean => List[VNode])](
      "Button"     -> (f => List(Button("Save", focused = f))),
      "CheckBox"   -> (f => List(CheckBox("Agree", checked = true, focused = f))),
      "RadioGroup" -> (f => RadioGroup(items, selectedIndex = 0, focusedIndex = if f then 1 else -1)),
      "Tabs"       -> (f => List(Tabs(items, activeIndex = 0, focusedIndex = if f then 1 else -1))),
      "MenuBar"    -> (f => MenuBar(menu, focused = f)),
      "ListView"   -> (f => List(ListView.view(ListView.State.of(items, 2), focused = f))),
      "Tree"       -> (f => Tree[String, String](items, Set.empty, if f then 0 else -1, identity))
    )
    views.foreach { case (widget, view) =>
      assert(emit(view(true), ColorDepth.Mono, false) != emit(view(false), ColorDepth.Mono, false), widget)
    }

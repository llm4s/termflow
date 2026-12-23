package termflow.tui.widgets

import org.scalatest.funsuite.AnyFunSuite
import termflow.tui.*
import termflow.tui.KeyDecoder.InputKey
import termflow.tui.KeyDecoder.Modifiers
import termflow.tui.widgets.ContextMenu.Result

class ContextMenuSpec extends AnyFunSuite:

  given Theme = Theme.dark

  private val items = Vector("Cut", "Copy", "Paste")

  // Widest label 5 + cursor 2 + border 2 = 9 wide, 5 high; opens at (4, 3) in a 30x12 frame.
  private val menu = ContextMenu.State.of(items, Rect(4, 2, 1, 1))

  private def press(state: ContextMenu.State, col: Int, row: Int, button: MouseButton = MouseButton.Left): Result =
    ContextMenu.handleMouse(state, MouseEvent.Press(button, col, row, Modifiers.none), 30, 12)

  private def screen(state: ContextMenu.State, width: Int = 30, height: Int = 12): Vector[String] =
    val root = RootNode(width, height, Nil, None, overlays = List(ContextMenu.view(state)))
    AnsiRenderer
      .buildFrame(root)
      .cells
      .toVector
      .map(_.filter(_.width > 0).map(c => if c.glyph.isEmpty then c.ch.toString else c.glyph).mkString)

  private def keys(state: ContextMenu.State, pressed: InputKey*): Result =
    pressed.foldLeft(Result.Open(state): Result) {
      case (Result.Open(s), key) => ContextMenu.handleKey(s, key)
      case (done, key)           => fail(s"$key after $done")
    }

  test("arrows, Home and End move the selection; Enter and Space pick it"):
    import InputKey.*
    assert(keys(menu, Enter) == Result.Picked(0))
    assert(keys(menu, ArrowDown, CharKey(' ')) == Result.Picked(1))
    assert(keys(menu, ArrowDown, ArrowDown, ArrowDown, Enter) == Result.Picked(2))
    assert(keys(menu, End, ArrowUp, Enter) == Result.Picked(1))
    assert(keys(menu, End, Home, ArrowUp, Enter) == Result.Picked(0))

  test("Esc dismisses, other keys change nothing"):
    assert(keys(menu, InputKey.ArrowDown, InputKey.Escape) == Result.Dismissed)
    assert(keys(menu, InputKey.CharKey('x'), InputKey.Tab) == Result.Open(menu))

  test("a left press picks the item under it, up to the edges of its row"):
    for
      (_, i) <- items.zipWithIndex
      col    <- List(5, 11)
    do assert(press(menu, col, 4 + i) == Result.Picked(i))

  test("every cell of the border keeps the menu open, every cell around it dismisses"):
    def ring(x1: Int, y1: Int, x2: Int, y2: Int) =
      for
        x <- x1 to x2
        y <- y1 to y2 if x == x1 || x == x2 || y == y1 || y == y2
      yield (x, y)
    ring(4, 3, 12, 7).foreach((x, y) => assert(press(menu, x, y) == Result.Open(menu), (x, y)))
    ring(3, 2, 13, 8).foreach((x, y) => assert(press(menu, x, y) == Result.Dismissed, (x, y)))
    assert(press(menu, 3, 8, MouseButton.Right) == Result.Dismissed)
    assert(press(menu, 6, 4, MouseButton.Right) == Result.Open(menu))

  test("only a press counts: the release of the click that opened the menu does not close it"):
    val events = List(
      MouseEvent.Release(MouseButton.Right, 4, 2, Modifiers.none),
      MouseEvent.Drag(MouseButton.Right, 6, 4, Modifiers.none),
      MouseEvent.Scroll(ScrollDirection.Down, 1, 1, Modifiers.none)
    )
    events.foreach(e => assert(ContextMenu.handleMouse(menu, e, 30, 12) == Result.Open(menu)))

  test("a click hits the drawn row also after a flip in the corner of the frame"):
    val corner = ContextMenu.State.of(items, Rect(30, 12, 1, 1))
    val rows   = screen(corner)
    assert(rows.map(_.indexOf("Copy")).filter(_ >= 0) == Vector(24)) // 0-based
    assert(rows.indexWhere(_.contains("Copy")) == 8)
    assert(press(corner, 25, 9) == Result.Picked(1))
    assert(press(corner, 30, 11) == Result.Open(corner)) // border, on the frame edge
    assert(press(corner, 30, 12) == Result.Dismissed)    // the anchor, below the menu

  test("wide characters and emoji make the menu as wide as they are drawn"):
    val wide = ContextMenu.State.of(Vector("貼り付け", "😀"), Rect(1, 1, 1, 1))
    assert(ContextMenu.view(wide).width == 12)
    val drawn = screen(wide).slice(1, 5).map(_.trim)
    assert(drawn == Vector("┌──────────┐", "│▸ 貼り付け│", "│  😀      │", "└──────────┘"))
    assert(press(wide, 11, 3) == Result.Picked(0))
    assert(press(wide, 12, 3) == Result.Open(wide))

  test("a long menu scrolls, and a click picks the item that is drawn there"):
    val long = ContextMenu.State.of((1 to 20).map(i => s"item $i").toVector, Rect(1, 1, 1, 1), visibleRows = 4)
    val Result.Open(end) = keys(long, InputKey.End): @unchecked
    assert(screen(end)(2).contains("item 17"))
    assert(press(end, 4, 3) == Result.Picked(16))
    assert(press(end, 4, 6) == Result.Picked(19))

  test("a menu larger than the frame is cut off"):
    val big = ContextMenu.State.of(Vector("a long label", "two", "three", "four"), Rect(3, 2, 1, 1))
    assert(screen(big, width = 6, height = 3).map(_.length) == Vector(6, 6, 6))
    assert(screen(big, width = 6, height = 3)(1) == "│▸ a l")

  test("an empty menu opens, picks nothing and can be closed"):
    val empty = ContextMenu.State.of(Vector.empty, Rect(1, 1, 1, 1))
    assert(screen(empty)(2).startsWith("│   │"))
    assert(keys(empty, InputKey.ArrowDown, InputKey.Enter) == Result.Open(empty))
    assert(press(empty, 3, 3) == Result.Open(empty))
    assert(keys(empty, InputKey.Escape) == Result.Dismissed)

  test("the menu hides the page from queries, and the focus is back when it closes"):
    val save  = FocusId("save")
    val focus = FocusManager(Vector(FocusId("name"), save)).focus(save)
    def page(open: Option[ContextMenu.State]) =
      Semantic.of(
        RootNode(
          30,
          12,
          List(Button("Save", focused = focus.isFocused(save))),
          None,
          overlays = open.map(ContextMenu.view(_)).toList
        )
      )
    val closed = List(Semantic(Role.Button, "Save", focused = true))
    assert(page(None) == closed)
    val Result.Open(second) = keys(menu, InputKey.ArrowDown): @unchecked
    val rows = items.zipWithIndex.map { (label, i) =>
      Semantic(Role.MenuItem, label, selected = i == 1, position = Some((i + 1, 3)))
    }
    assert(page(Some(second)) == List(Semantic(Role.Menu, focused = true, children = rows.toList)))
    val afterEsc = ContextMenu.handleKey(second, InputKey.Escape) match
      case Result.Open(state) => Some(state)
      case _                  => None
    assert(page(afterEsc) == closed)

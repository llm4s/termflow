package termflow.tui.widgets

import termflow.tui.*

/**
 * A menu that opens beside something: the clicked cell, a button, a list row.
 *
 * The app keeps an `Option[ContextMenu.State]` in its model and, while it is
 * defined, sends every key and mouse event to the menu:
 *
 * {{{
 * // Open it, by right-click or by a key:
 * case Mouse(MouseEvent.Press(MouseButton.Right, col, row, _)) =>
 *   m.copy(menu = Some(ContextMenu.State.of(Vector("Copy", "Paste"), Rect(col, row, 1, 1))))
 *
 * // While it is open:
 * val result = key match
 *   case Mouse(event) => ContextMenu.handleMouse(menu, event, rootWidth, rootHeight)
 *   case _            => ContextMenu.handleKey(menu, key)
 * result match
 *   case ContextMenu.Result.Open(next)  => m.copy(menu = Some(next))
 *   case ContextMenu.Result.Picked(idx) => run(idx, m.copy(menu = None))
 *   case ContextMenu.Result.Dismissed   => m.copy(menu = None)
 *
 * // In view:
 * RootNode(width, height, children, input, overlays = m.menu.map(ContextMenu.view(_)).toList)
 * }}}
 *
 * Do not change the [[FocusManager]] when the menu opens. Then the same element
 * has the focus again when it closes.
 *
 * Rows look and scroll like those of a [[ListView]]. See
 * [[OverlayPosition.Anchored]] for where the menu opens.
 */
object ContextMenu:

  /**
   * State of an open menu.
   *
   * @param list   The items and the selected one.
   * @param anchor What the menu opens beside, in coordinates of the root frame.
   */
  final case class State(list: ListView.State[String], anchor: Rect)

  object State:

    /** A menu with the first item selected. It scrolls if it has more than `visibleRows` items. */
    def of(items: Vector[String], anchor: Rect, visibleRows: Int = 10): State =
      State(ListView.State.of(items, math.min(items.size, visibleRows)), anchor)

  /** What a key or mouse event did to an open menu. */
  enum Result:
    /** The menu stays open, with this state. */
    case Open(state: State)

    /** The user picked the item with this index. Close the menu. */
    case Picked(index: Int)

    /** The user left the menu without a pick. Close the menu. */
    case Dismissed

  /**
   * `Esc` dismisses, `Enter` / Space picks the selected item, and `↑` / `↓` /
   * `Home` / `End` move the selection. Other keys do nothing.
   */
  def handleKey(state: State, key: KeyDecoder.InputKey): Result =
    if key == KeyDecoder.InputKey.Escape then Result.Dismissed
    else
      val (list, picked) = ListView.handleKey(state.list, key)(Some(_))
      if picked.isDefined then Result.Picked(list.selected) else Result.Open(state.copy(list = list))

  /**
   * A press of any button outside the menu dismisses it, and a left press on an
   * item picks it. Everything else leaves the menu as it is: the border, other
   * buttons inside, the wheel, and the release of the button that opened it.
   *
   * @param rootWidth  Width of the [[RootNode]] the menu is drawn in.
   * @param rootHeight Height of that [[RootNode]].
   */
  def handleMouse(state: State, event: MouseEvent, rootWidth: Int, rootHeight: Int): Result =
    event match
      case MouseEvent.Press(button, col, row, _) =>
        val box  = frame(state).rect(rootWidth, rootHeight)
        val rows = Rect(box.x + 1, box.y + 1, box.width - 2, box.height - 2)
        val item = state.list.scrollOffset + row - rows.y
        if !box.contains(col, row) then Result.Dismissed
        else if button == MouseButton.Left && rows.contains(col, row) && item < state.list.size then Result.Picked(item)
        else Result.Open(state)
      case _ => Result.Open(state)

  /** The menu as a modal overlay: the base view shows no cursor while it is open. */
  def view(state: State)(using theme: Theme): Overlay =
    val box  = frame(state)
    val rows = ListView.view(state.list, Coord(XCoord(2), YCoord(2)), lineWidth = box.width - 2, focused = true)
    val border =
      BoxNode(
        XCoord(1),
        YCoord(1),
        box.width,
        box.height,
        List(asMenu(rows)),
        Style(border = true, fg = theme.border),
        theme.chars
      )
    box.copy(children = List(border))

  /** The overlay without content, for [[view]] and [[handleMouse]] to agree on its place and size. */
  private def frame(state: State): Overlay =
    val labels = state.list.items.map(WCWidth.stringWidth).maxOption.getOrElse(0)
    Overlay(
      position = OverlayPosition.Anchored(state.anchor),
      width = ListView.width(labels + 2) + 2, // the cursor column, then the border
      height = state.list.visibleRows + 2,
      children = Nil,
      inputCapture = InputCapture.Modal
    )

  private def asMenu(node: VNode): VNode = node match
    case box: BoxNode =>
      box.copy(children = box.children.map(asMenu), semantic = box.semantic.map(_.copy(role = Role.Menu)))
    case row: TextNode => row.copy(semantic = row.semantic.map(_.copy(role = Role.MenuItem)))
    case other         => other

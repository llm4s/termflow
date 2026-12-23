package termflow.tui

/** What kind of element a [[Semantic]] describes. */
enum Role:
  case Button, CheckBox, TextField, List, ListItem, Menu, MenuItem, Dialog

/**
 * What a node means, as opposed to how it is drawn. It never changes the
 * screen. Tests can look elements up by it, whatever their position.
 *
 * @param label    Name of the element, e.g. a button's text.
 * @param value    Current content: a field's text or a dialog's message. If the
 *                 screen hides the text, as in a password field, put the drawn
 *                 text here and never the real one.
 * @param focused  Whether the element, or something inside it, has the focus.
 * @param selected Whether a list or menu item is the selected one, also while the list
 *                 is not focused.
 * @param checked  State of a checkbox, `None` for other elements.
 * @param position 1-based position and total, e.g. `(3, 10)` for item 3 of 10.
 * @param children Elements inside this one that have no node of their own.
 *                 Elements drawn by child nodes are added by [[Semantic.of]].
 */
final case class Semantic(
  role: Role,
  label: String = "",
  value: Option[String] = None,
  focused: Boolean = false,
  selected: Boolean = false,
  checked: Option[Boolean] = None,
  position: Option[(Int, Int)] = None,
  children: List[Semantic] = Nil
)

object Semantic:

  /**
   * The elements of a view, in drawing order. While an overlay with
   * `InputCapture.Modal` is open, only the topmost such overlay counts.
   */
  def of(root: RootNode): List[Semantic] =
    root.overlays.findLast(_.inputCapture == InputCapture.Modal) match
      case Some(modal) => (modal.children ++ modal.input).flatMap(ofNode)
      case None =>
        val base = root.children ++ AnsiRenderer.layoutChildren(root) ++ root.input
        (base ++ root.overlays.flatMap(o => o.children ++ o.input)).flatMap(ofNode)

  private def ofNode(node: VNode): List[Semantic] =
    val inner = node match
      case box: BoxNode => box.children.flatMap(ofNode)
      case _            => Nil
    node.semantic.fold(inner)(s => List(s.copy(children = s.children ++ inner)))

package termflow.tui

/**
 * Position of an [[Overlay]] relative to the parent root frame.
 *
 * Resolved to absolute `(x, y)` coordinates by the renderer based on the
 * overlay's own width/height and the root's frame dimensions, so apps don't
 * have to recompute positions on resize.
 */
enum OverlayPosition:
  /** Centred horizontally and vertically inside the root frame. */
  case Centered

  /** Pinned to the top-left corner with a small inset. */
  case TopLeft

  /** Pinned to the top-right corner with a small inset. */
  case TopRight

  /** Pinned to the bottom-left corner with a small inset. */
  case BottomLeft

  /** Pinned to the bottom-right corner with a small inset. */
  case BottomRight

  /** Anchored at an explicit `(x, y)`. The simple escape hatch. */
  case At(x: XCoord, y: YCoord)

  /**
   * Beside `anchor`, e.g. a button or the clicked cell (`Rect(col, row, 1, 1)`),
   * in coordinates of the root frame.
   *
   * Opens below the anchor, with the left edges aligned. Without room below it
   * opens above; without room to the right, the right edges are aligned. If
   * neither side has room, it moves just far enough to stay on the screen and
   * may cover the anchor. An overlay larger than the screen starts at the first
   * column or row, and its end is cut off.
   */
  case Anchored(anchor: Rect)

object OverlayPosition:
  /** Standard inset (1 cell from each edge) used by the corner positions. */
  val cornerInset: Int = 1

  /**
   * Resolve a position to an absolute top-left `(x, y)` for an overlay of
   * the given `(width, height)` rendered inside `(rootWidth, rootHeight)`.
   *
   * Off-screen results are clamped so an oversized overlay stays anchored
   * at `(1, 1)` rather than producing negative coordinates.
   */
  def resolve(
    pos: OverlayPosition,
    overlayWidth: Int,
    overlayHeight: Int,
    rootWidth: Int,
    rootHeight: Int
  ): (XCoord, YCoord) =
    val (rawX, rawY) = pos match
      case Centered =>
        val cx = ((rootWidth - overlayWidth) / 2) + 1
        val cy = ((rootHeight - overlayHeight) / 2) + 1
        (cx, cy)
      case TopLeft =>
        (1 + cornerInset, 1 + cornerInset)
      case TopRight =>
        ((rootWidth - overlayWidth - cornerInset) + 1, 1 + cornerInset)
      case BottomLeft =>
        (1 + cornerInset, (rootHeight - overlayHeight - cornerInset) + 1)
      case BottomRight =>
        ((rootWidth - overlayWidth - cornerInset) + 1, (rootHeight - overlayHeight - cornerInset) + 1)
      case At(x, y) =>
        (x.value, y.value)
      case Anchored(a) =>
        (
          fit(a.x, a.right - overlayWidth + 1, overlayWidth, rootWidth),
          fit(a.bottom + 1, a.y - overlayHeight, overlayHeight, rootHeight)
        )
    val clampedX = math.max(1, rawX)
    val clampedY = math.max(1, rawY)
    (XCoord(clampedX), YCoord(clampedY))

  /** The first of the two starts at which `size` cells fit in `1..rootSize`, or else the nearest one to `preferred`. */
  private def fit(preferred: Int, flipped: Int, size: Int, rootSize: Int): Int =
    val lastStart = rootSize - size + 1
    List(preferred, flipped).find(start => start >= 1 && start <= lastStart).getOrElse(math.min(preferred, lastStart))

/**
 * How an [[Overlay]] interacts with input directed at the underlying frame.
 *
 * The renderer enforces visual stacking unconditionally; input semantics are
 * the caller's responsibility — apps decide based on the overlay's
 * `inputCapture` whether to ignore base-view key events while the overlay is
 * up. The renderer suppresses the base view's [[InputNode]] when any overlay
 * sets `inputCapture = Modal`, so the hardware cursor follows the dialog.
 */
enum InputCapture:
  /** Visual only; base view continues to own the cursor and receive input. */
  case None

  /** Base view's input is suppressed while this overlay is shown. */
  case Modal

/**
 * A positioned, sized rectangle of children rendered on top of the base view.
 *
 * Use overlays for transient UI that doesn't reflow the base view: confirm
 * dialogs, command palettes, autocompletion popups, devtools panes. The base
 * view's `view` function does not need to know an overlay is up — apps
 * compose `RootNode(... overlays = List(...))` from their model state.
 *
 * Overlays inside a `RootNode.overlays` list are drawn bottom-to-top in
 * document order, so later entries paint over earlier ones.
 *
 * @param position     Where to anchor the overlay's top-left.
 * @param width        Cell width.
 * @param height       Cell height.
 * @param children     Child VNodes. Coordinates are local to the overlay's
 *                     own top-left when relative-coord layout lands; until
 *                     then they are absolute (1-based) just like
 *                     [[RootNode.children]].
 * @param input        Optional input the overlay owns. Suppresses base
 *                     view's input under [[InputCapture.Modal]].
 * @param inputCapture Whether base-view input is suppressed.
 */
final case class Overlay(
  position: OverlayPosition,
  width: Int,
  height: Int,
  children: List[VNode],
  input: Option[InputNode] = None,
  inputCapture: InputCapture = InputCapture.None
):

  /**
   * The cells this overlay covers in a [[RootNode]] of the given size. Use it to
   * tell a click inside the overlay from one outside.
   */
  def rect(rootWidth: Int, rootHeight: Int): Rect =
    val (x, y) = OverlayPosition.resolve(position, width, height, rootWidth, rootHeight)
    Rect(x.value, y.value, width, height)

package termflow.apps.editor

import termflow.tui.*
import termflow.tui.Tui.*
import termflow.tui.TuiPrelude.*
import termflow.tui.widgets

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths
import scala.util.Try

/**
 * Multi-buffer text editor sample (Stage 4 §3.2).
 *
 * Demonstrates `widgets.MultiLineInput` + `widgets.SplitPane` +
 * `widgets.MenuBar` + `widgets.ContextMenu` working together: a menu
 * bar across the top, a buffer list on the left, and the active buffer's
 * editor on the right. Files open via a `Dialogs.textInput` overlay;
 * quitting with unsaved buffers, or closing one, triggers a
 * `Dialogs.confirm` overlay.
 *
 * ## Keys (editor focus)
 *
 *   - `Ctrl+N`            — new untitled buffer
 *   - `Ctrl+O`            — open path dialog
 *   - `Ctrl+S`            — save (writes to the buffer's path; refuses
 *                           untitled buffers)
 *   - `Ctrl+W`            — close current buffer, asking first if it has
 *                           unsaved changes (last-buffer close leaves an
 *                           empty untitled buffer)
 *   - `F4`                — next buffer
 *   - `F2`                — focus the menu bar
 *   - `F3` or right-click — context menu for the current buffer; `Esc` or a
 *                           click outside closes it
 *   - `q` is *not* a quit key — it's a printable character. Use
 *     `Ctrl+Q`, `Ctrl+C`, or *File → Quit*.
 *
 * ## Keys (menu focus)
 *
 *   - `←` / `→`           — switch menu
 *   - `↑` / `↓`           — move within the open menu
 *   - `Enter` / `Space`   — open / pick the cursor item
 *   - `Esc`               — return focus to the editor
 *
 * Run with `sbt editorDemo`.
 */
object EditorApp:

  // ---- Buffer / Model ------------------------------------------------------

  final case class Buffer(
    name: String,
    path: Option[Path],
    state: widgets.MultiLineInput.State,
    dirty: Boolean,
    lineEnding: String = "\n"
  ):
    def label: String = (if dirty then "* " else "  ") + name

    /** With `next` as its state, marked as changed if that changes the text. */
    def edited(next: widgets.MultiLineInput.State): Buffer =
      copy(state = next, dirty = dirty || next.lines != state.lines)

  enum Dialog:
    case OpenPath(input: Prompt.State)
    case ConfirmQuit(yesFocused: Boolean, dirtyCount: Int)
    case ConfirmClose(yesFocused: Boolean)
    case Context(menu: widgets.ContextMenu.State)

  enum Focus:
    case Editor
    case Menu

  final case class Model(
    width: Int,
    height: Int,
    buffers: Vector[Buffer],
    active: Int,
    menu: widgets.MenuBar.State,
    focus: Focus,
    splitRatio: Double,
    dialog: Option[Dialog],
    status: String,
    input: Sub[Msg]
  ):
    def activeBuffer: Buffer = buffers(active)

    /** Size of the drawn frame, which can be larger than a small terminal. */
    def frameWidth: Int  = math.max(60, width)
    def frameHeight: Int = math.max(15, height)

    def replaceActive(b: Buffer): Model =
      copy(buffers = buffers.updated(active, b))

  enum Msg:
    case KeyPressed(k: KeyDecoder.InputKey)
    case KeyError(t: Throwable)
    case Quit

  // ---- Menu definition -----------------------------------------------------

  val FileMenuIdx: Int = 0
  val EditMenuIdx: Int = 1

  val FileMenuItems: Vector[String] =
    Vector("New", "Open…", "Save", "Close", "Quit")
  val EditMenuItems: Vector[String] =
    Vector("Clear")

  val InitialMenuState: widgets.MenuBar.State =
    widgets.MenuBar.State(
      menus = Vector(
        widgets.MenuBar.Menu("File", FileMenuItems),
        widgets.MenuBar.Menu("Edit", EditMenuItems)
      )
    )

  /** Context menu items, each with the menu bar item it stands for. */
  val ContextItems: Vector[(String, (Int, Int))] =
    Vector("Save" -> (FileMenuIdx, 2), "Close" -> (FileMenuIdx, 3), "Clear" -> (EditMenuIdx, 0))

  /** Row of the first buffer in the buffer list, below the menu bar and the list's title. */
  private val FirstBufferRow = 3

  // ---- Initial model -------------------------------------------------------

  def initialModel(width: Int, height: Int, input: Sub[Msg]): Model =
    Model(
      width = width,
      height = height,
      buffers = Vector(Buffer("untitled", None, widgets.MultiLineInput.State.empty, dirty = false)),
      active = 0,
      menu = InitialMenuState,
      focus = Focus.Editor,
      splitRatio = 0.25,
      dialog = None,
      status = "Ready",
      input = input
    )

  // ---- File operations -----------------------------------------------------

  private def loadFile(path: Path): Either[String, Buffer] =
    Try {
      val text  = Files.readString(path, StandardCharsets.UTF_8)
      val state = widgets.MultiLineInput.State.of(text)
      val name  = Option(path.getFileName).map(_.toString).getOrElse(path.toString)
      // The first line decides for the whole file.
      val lineEnding = if text.linesWithSeparators.nextOption().exists(_.endsWith("\r\n")) then "\r\n" else "\n"
      Buffer(name, Some(path.toAbsolutePath), state, dirty = false, lineEnding)
    }.toEither.left.map(e => s"open failed: ${e.getClass.getSimpleName}")

  private def saveBuffer(b: Buffer): Either[String, Buffer] =
    b.path match
      case None => Left("untitled buffer — nothing to save (open a path first)")
      case Some(p) =>
        Try {
          Files.writeString(p, b.state.lines.mkString(b.lineEnding), StandardCharsets.UTF_8)
          b.copy(dirty = false)
        }.toEither.left.map(e => s"save failed: ${e.getClass.getSimpleName}")

  // ---- Buffer ops on the model --------------------------------------------

  private def newBuffer(m: Model): Model =
    val nextN = m.buffers.count(_.path.isEmpty) + 1
    val name  = if nextN == 1 then "untitled" else s"untitled-$nextN"
    val b     = Buffer(name, None, widgets.MultiLineInput.State.empty, dirty = false)
    m.copy(
      buffers = m.buffers :+ b,
      active = m.buffers.size,
      status = s"new buffer: $name",
      focus = Focus.Editor
    )

  private def requestClose(m: Model): Model =
    if m.activeBuffer.dirty then m.copy(dialog = Some(Dialog.ConfirmClose(yesFocused = false)))
    else closeActive(m)

  private def closeActive(m: Model): Model =
    if m.buffers.size == 1 then
      // Replace the only buffer with a fresh untitled one.
      m.copy(
        buffers = Vector(Buffer("untitled", None, widgets.MultiLineInput.State.empty, dirty = false)),
        active = 0,
        status = "buffer closed"
      )
    else
      val remaining = m.buffers.patch(m.active, Nil, 1)
      m.copy(
        buffers = remaining,
        active = math.min(m.active, remaining.size - 1),
        status = "buffer closed"
      )

  private def nextBuffer(m: Model): Model =
    if m.buffers.size <= 1 then m
    else m.copy(active = (m.active + 1) % m.buffers.size, status = "switched buffer")

  private def saveActive(m: Model): Model =
    saveBuffer(m.activeBuffer) match
      case Right(b)  => m.replaceActive(b).copy(status = s"saved ${b.name}")
      case Left(err) => m.copy(status = err)

  private def openPath(m: Model, raw: String): Model =
    val trimmed = raw.trim
    if trimmed.isEmpty then m.copy(dialog = None, status = "open cancelled")
    else
      Try(Paths.get(trimmed)).toEither match
        case Left(_) => m.copy(dialog = None, status = s"invalid path: $trimmed")
        case Right(p) =>
          loadFile(p) match
            case Left(err) => m.copy(dialog = None, status = err)
            case Right(b) =>
              m.copy(
                buffers = m.buffers :+ b,
                active = m.buffers.size,
                dialog = None,
                status = s"opened ${b.name}",
                focus = Focus.Editor
              )

  // ---- Menu pick → action --------------------------------------------------

  /** Translate a `(menuIdx, itemIdx)` pick into the resulting model. */
  private def applyMenuPick(m: Model, menuIdx: Int, itemIdx: Int): Model =
    (menuIdx, itemIdx) match
      case (FileMenuIdx, 0) => newBuffer(m).copy(focus = Focus.Editor)
      case (FileMenuIdx, 1) => m.copy(dialog = Some(Dialog.OpenPath(Prompt.State())), focus = Focus.Editor)
      case (FileMenuIdx, 2) => saveActive(m).copy(focus = Focus.Editor)
      case (FileMenuIdx, 3) => requestClose(m).copy(focus = Focus.Editor)
      case (FileMenuIdx, 4) => requestQuit(m)
      case (EditMenuIdx, 0) =>
        val cleared = m.activeBuffer.edited(widgets.MultiLineInput.State.empty)
        m.replaceActive(cleared).copy(focus = Focus.Editor, status = "cleared")
      case _ => m.copy(focus = Focus.Editor)

  private def openContextMenu(m: Model, anchor: Rect): Model =
    m.copy(dialog = Some(Dialog.Context(widgets.ContextMenu.State.of(ContextItems.map(_._1), anchor))))

  private def requestQuit(m: Model): Model =
    val dirty = m.buffers.count(_.dirty)
    if dirty == 0 then m.copy(status = "quit")
    else m.copy(dialog = Some(Dialog.ConfirmQuit(yesFocused = false, dirtyCount = dirty)), focus = Focus.Editor)

  // ---- Key dispatch --------------------------------------------------------

  /**
   * Pure step. Returns either a new model, or a marker that the caller
   * should exit the runtime. Keeps `update` thin.
   */
  enum StepResult:
    case StayInModel(model: Model)
    case ExitNow(model: Model)

  def step(m: Model, msg: Msg): StepResult =
    import KeyDecoder.InputKey.Ctrl
    msg match
      case Msg.Quit        => StepResult.ExitNow(m)
      case Msg.KeyError(_) => StepResult.StayInModel(m)
      // Also inside a dialog, which the quit question then replaces.
      case Msg.KeyPressed(Ctrl('Q') | Ctrl('C')) => exitIfQuit(requestQuit(m.copy(dialog = None)))
      case Msg.KeyPressed(k) =>
        m.dialog match
          case Some(d) => exitIfQuit(handleDialogKey(m, d, k))
          case None    => handleNormalKey(m, k)

  /** A quit that needs no (more) confirmation leaves no dialog and status "quit". */
  private def exitIfQuit(m: Model): StepResult =
    if m.dialog.isEmpty && m.status == "quit" then StepResult.ExitNow(m)
    else StepResult.StayInModel(m)

  private def handleDialogKey(m: Model, d: Dialog, k: KeyDecoder.InputKey): Model =
    import KeyDecoder.InputKey.*
    d match
      case Dialog.OpenPath(input) =>
        k match
          case Enter =>
            openPath(m, Prompt.render(input))
          case Escape =>
            m.copy(dialog = None, status = "open cancelled")
          case Ctrl(_) => m // Prompt would clear the path on Ctrl+D
          case _ =>
            val (next, _) = Prompt.handleKey(input, k)(App.toMsg)
            m.copy(dialog = Some(Dialog.OpenPath(next)))

      case Dialog.ConfirmQuit(yesFocused, count) =>
        k match
          case ArrowLeft | ArrowRight | Tab | BackTab =>
            m.copy(dialog = Some(Dialog.ConfirmQuit(!yesFocused, count)))
          case Enter | CharKey(' ') =>
            if yesFocused then m.copy(dialog = None, status = "quit")
            else m.copy(dialog = None, status = "stay")
          case Escape =>
            m.copy(dialog = None, status = "stay")
          case _ => m

      case Dialog.ConfirmClose(yesFocused) =>
        k match
          case ArrowLeft | ArrowRight | Tab | BackTab =>
            m.copy(dialog = Some(Dialog.ConfirmClose(!yesFocused)))
          case Enter | CharKey(' ') if yesFocused =>
            closeActive(m.copy(dialog = None))
          case Enter | CharKey(' ') | Escape =>
            m.copy(dialog = None, status = "stay")
          case _ => m

      case Dialog.Context(menu) =>
        import widgets.ContextMenu.Result
        val result = k match
          case Mouse(event) => widgets.ContextMenu.handleMouse(menu, event, m.frameWidth, m.frameHeight)
          case _            => widgets.ContextMenu.handleKey(menu, k)
        result match
          case Result.Open(next) => m.copy(dialog = Some(Dialog.Context(next)))
          case Result.Dismissed  => m.copy(dialog = None)
          case Result.Picked(idx) =>
            val (menuIdx, itemIdx) = ContextItems(idx)._2
            applyMenuPick(m.copy(dialog = None), menuIdx, itemIdx)

  private def handleNormalKey(m: Model, k: KeyDecoder.InputKey): StepResult =
    import KeyDecoder.InputKey.*
    k match
      // Buffer + IO shortcuts.
      case Ctrl('N') => StepResult.StayInModel(newBuffer(m))
      case Ctrl('O') => StepResult.StayInModel(m.copy(dialog = Some(Dialog.OpenPath(Prompt.State()))))
      case Ctrl('S') => StepResult.StayInModel(saveActive(m))
      case Ctrl('W') => StepResult.StayInModel(requestClose(m))
      case F4        => StepResult.StayInModel(nextBuffer(m))
      case F2        => StepResult.StayInModel(m.copy(focus = Focus.Menu))
      case F3        => StepResult.StayInModel(openContextMenu(m, Rect(1, FirstBufferRow + m.active, 1, 1)))
      case Mouse(MouseEvent.Press(MouseButton.Right, col, row, _)) =>
        StepResult.StayInModel(openContextMenu(m, Rect(col, row, 1, 1)))
      case _ =>
        m.focus match
          case Focus.Menu =>
            k match
              case Escape => StepResult.StayInModel(m.copy(focus = Focus.Editor))
              case _ =>
                val r         = widgets.MenuBar.handleKey(m.menu, k)
                val withState = m.copy(menu = r.state)
                r.picked match
                  case Some((mi, ii)) => exitIfQuit(applyMenuPick(withState, mi, ii))
                  case None           => StepResult.StayInModel(withState)
          case Focus.Editor =>
            // Forward to MultiLineInput.
            val (nextState, _) = widgets.MultiLineInput.handleKey[Msg](m.activeBuffer.state, k)
            val nextBuf        = m.activeBuffer.edited(nextState)
            StepResult.StayInModel(m.replaceActive(nextBuf))

  // ---- View ---------------------------------------------------------------

  private def view(m: Model): RootNode =
    given Theme = Theme.dark
    val w       = m.frameWidth
    val h       = m.frameHeight

    // Menu bar at row 1.
    val menuNodes = widgets.MenuBar(
      m.menu,
      at = Coord(1.x, 1.y),
      focused = m.focus == Focus.Menu
    )

    // Split pane occupies rows 2 .. (h - 1). Row h is status bar.
    val splitTop    = 2
    val splitHeight = math.max(3, h - 2 - 1)

    val statusBar = widgets.StatusBar(
      left = s" buf ${m.active + 1}/${m.buffers.size} · ${m.activeBuffer.label.trim} ",
      center = s" ${m.status} ",
      right = " Ctrl+Q quit ",
      width = w,
      at = Coord(1.x, h.y)
    )

    val splitNodes = widgets.SplitPane(
      first = (origin: Coord, fw: Int, fh: Int) => bufferList(m, origin, fw, fh),
      second = (origin: Coord, fw: Int, fh: Int) => editorPane(m, origin, fw, fh),
      width = w,
      height = splitHeight,
      direction = widgets.SplitPane.Direction.Horizontal,
      at = Coord(1.x, splitTop.y),
      splitRatio = m.splitRatio,
      gap = 1
    )

    // Overlay (textInput / confirm) renders above everything else.
    val overlay: List[Overlay] = m.dialog match
      case None => Nil
      case Some(Dialog.OpenPath(input)) =>
        List(
          Dialogs.textInput(
            title = "Open file",
            prompt = "Path:",
            value = Prompt.render(input),
            cursor = input.cursor,
            okFocused = true
          )
        )
      case Some(Dialog.ConfirmQuit(yes, count)) =>
        List(
          Dialogs.confirm(
            prompt = s"$count buffer${if count == 1 then "" else "s"} unsaved. Quit anyway?",
            yesFocused = yes,
            title = "Quit"
          )
        )
      case Some(Dialog.ConfirmClose(yes)) =>
        List(
          Dialogs.confirm(
            prompt = s"${m.activeBuffer.name} has unsaved changes. Close anyway?",
            yesFocused = yes,
            title = "Close"
          )
        )
      case Some(Dialog.Context(menu)) => List(widgets.ContextMenu.view(menu))

    RootNode(
      width = w,
      height = h,
      children = menuNodes ++ splitNodes :+ statusBar,
      input = None,
      overlays = overlay
    )

  /** Left pane: list of buffers. */
  private def bufferList(m: Model, origin: Coord, w: Int, h: Int)(using theme: Theme): List[VNode] =
    val title = TextNode(
      origin.x,
      origin.y,
      List(Text("Buffers", Style(fg = theme.primary, bold = true)))
    )
    val rows = m.buffers.zipWithIndex.toList.map { case (b, idx) =>
      val style =
        if idx == m.active then Style(fg = theme.background, bg = theme.primary, bold = true)
        else Style(fg = theme.foreground)
      val text = WCWidth.fitToCells(b.label, math.max(1, w - 1))
      TextNode(origin.x, origin.y + 1 + idx, List(Text(text, style)))
    }
    val _ = h
    title :: rows

  /** Right pane: the active MultiLineInput. */
  private def editorPane(m: Model, origin: Coord, w: Int, h: Int)(using theme: Theme): List[VNode] =
    val header = TextNode(
      origin.x,
      origin.y,
      List(
        Text(m.activeBuffer.label.trim, Style(fg = theme.primary, bold = true)),
        " — ".text(fg = theme.secondary),
        Text(
          m.activeBuffer.path.map(_.toString).getOrElse("(unsaved)"),
          Style(fg = theme.secondary, italic = true)
        )
      )
    )
    val body = widgets.MultiLineInput.render(
      m.activeBuffer.state,
      width = math.max(1, w),
      height = math.max(1, h - 1),
      at = Coord(origin.x, origin.y + 1),
      focused = m.focus == Focus.Editor
    )
    header :: body

  // ---- App ----------------------------------------------------------------

  object App extends TuiApp[Model, Msg]:

    override def init(ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
      val keys = Sub.InputKey[Msg](
        msg = Msg.KeyPressed.apply,
        onError = Msg.KeyError.apply,
        ctx = ctx
      )
      initialModel(ctx.terminal.width, ctx.terminal.height, keys).tui

    override def update(m: Model, msg: Msg, ctx: RuntimeCtx[Msg]): Tui[Model, Msg] =
      val sized = m.copy(width = ctx.terminal.width, height = ctx.terminal.height)
      step(sized, msg) match
        case StepResult.StayInModel(next) => next.tui
        case StepResult.ExitNow(next)     => Tui(next, Cmd.Exit)

    override def view(m: Model): RootNode = EditorApp.view(m)

    override def toMsg(input: PromptLine): Result[Msg] =
      val _ = input
      Left(TermFlowError.Validation("EditorApp has no prompt"))

  def main(args: Array[String]): Unit =
    val _ = args
    TuiRuntime.run(App)

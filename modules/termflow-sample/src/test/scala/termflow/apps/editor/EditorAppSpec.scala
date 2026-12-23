package termflow.apps.editor

import org.scalatest.BeforeAndAfterAll
import org.scalatest.funsuite.AnyFunSuite
import termflow.testkit.KeySim
import termflow.testkit.MouseSim
import termflow.testkit.TuiTestDriver
import termflow.tui.KeyDecoder.InputKey
import termflow.tui.MouseButton
import termflow.tui.Role
import termflow.tui.Semantic
import termflow.tui.Sub

import java.nio.file.Files
import java.nio.file.Path
import scala.compiletime.uninitialized

class EditorAppSpec extends AnyFunSuite with BeforeAndAfterAll:

  private var tmpDir: Path = uninitialized

  override def beforeAll(): Unit =
    tmpDir = Files.createTempDirectory("termflow-editor-spec-")
    val _ = Files.writeString(tmpDir.resolve("hello.txt"), "hello world\nsecond line\n")

  override def afterAll(): Unit =
    if tmpDir != null then
      Files.list(tmpDir).iterator.forEachRemaining { p =>
        val _ = Files.deleteIfExists(p)
      }
      val _ = Files.deleteIfExists(tmpDir)

  private def freshModel: EditorApp.Model =
    EditorApp.initialModel(width = 100, height = 30, input = Sub.NoSub)

  private def step(m: EditorApp.Model, key: InputKey): EditorApp.Model =
    EditorApp.step(m, EditorApp.Msg.KeyPressed(key)) match
      case EditorApp.StepResult.StayInModel(next) => next
      case EditorApp.StepResult.ExitNow(next)     => next

  // ---- Initial state ------------------------------------------------------

  test("initial model has a single untitled buffer in editor focus"):
    val m = freshModel
    assert(m.buffers.size == 1)
    assert(m.buffers.head.path.isEmpty)
    assert(m.active == 0)
    assert(m.focus == EditorApp.Focus.Editor)
    assert(m.dialog.isEmpty)

  // ---- Buffer ops ---------------------------------------------------------

  test("Ctrl+N creates a new buffer and focuses it"):
    val m  = freshModel
    val m1 = step(m, KeySim.ctrl('N'))
    assert(m1.buffers.size == 2)
    assert(m1.active == 1)
    assert(m1.buffers(1).path.isEmpty)

  test("F4 cycles to the next buffer"):
    val m  = freshModel
    val m1 = step(m, KeySim.ctrl('N'))
    assert(m1.active == 1)
    val m2 = step(m1, KeySim.f(4))
    assert(m2.active == 0)

  test("Ctrl+W on the only buffer leaves a fresh untitled buffer"):
    val m = freshModel
    // Make it dirty first.
    val m1 = step(m, KeySim.char('x'))
    assert(m1.buffers.head.dirty)
    val m2 = List(KeySim.ctrl('W'), KeySim.Tab, KeySim.Enter).foldLeft(m1)(step)
    assert(m2.dialog.isEmpty)
    assert(m2.buffers.size == 1)
    assert(!m2.buffers.head.dirty)

  test("Ctrl+W and File → Close ask before closing a changed buffer, and No or Esc keeps it"):
    val changed = List(KeySim.ctrl('N'), KeySim.char('x')).foldLeft(freshModel)(step)
    val viaMenu = Seq(KeySim.f(2), KeySim.Enter) ++ Seq.fill(3)(KeySim.ArrowDown) :+ KeySim.Enter
    for
      close  <- List(Seq(KeySim.ctrl('W')), viaMenu)
      answer <- List(KeySim.Enter, KeySim.Escape)
    do
      val asked = close.foldLeft(changed)(step)
      assert(asked.dialog.isDefined && asked.buffers == changed.buffers)
      val kept = step(asked, answer)
      assert(kept.dialog.isEmpty && kept.buffers == changed.buffers)

  test("Ctrl+W closes an unchanged buffer without asking"):
    val m = List(KeySim.ctrl('N'), KeySim.ctrl('W')).foldLeft(freshModel)(step)
    assert(m.dialog.isEmpty && m.buffers.size == 1)

  test("only a key that changes the text marks the buffer as changed"):
    val still = List(KeySim.ArrowLeft, KeySim.ArrowDown, KeySim.End, KeySim.Backspace, KeySim.Escape)
    assert(!still.foldLeft(freshModel)(step).activeBuffer.dirty)
    val typed = step(freshModel, KeySim.char('x'))
    assert(step(typed, KeySim.ArrowLeft).activeBuffer.dirty)

  // ---- Editor key forwarding ---------------------------------------------

  test("printable characters are forwarded to the active buffer"):
    val m  = freshModel
    val m1 = "hi".foldLeft(m)((acc, c) => step(acc, KeySim.char(c)))
    assert(m1.activeBuffer.state.text == "hi")
    assert(m1.activeBuffer.dirty)

  test("Enter inside the editor produces a new line, not a quit"):
    val m  = freshModel
    val m1 = step(m, KeySim.char('a'))
    val m2 = step(m1, KeySim.Enter)
    val m3 = step(m2, KeySim.char('b'))
    assert(m3.activeBuffer.state.text == "a\nb")

  // ---- Open / Save -------------------------------------------------------

  test("Ctrl+O opens the OpenPath dialog; typed text accumulates; Enter loads file"):
    val m  = freshModel
    val m1 = step(m, KeySim.ctrl('O'))
    assert(m1.dialog.exists(_.isInstanceOf[EditorApp.Dialog.OpenPath]))
    val path = tmpDir.resolve("hello.txt").toAbsolutePath.toString
    val m2   = path.foldLeft(m1)((acc, c) => step(acc, KeySim.char(c)))
    val m3   = step(m2, KeySim.Enter)
    assert(m3.dialog.isEmpty)
    assert(m3.buffers.size == 2)
    assert(m3.activeBuffer.path.isDefined)
    assert(m3.activeBuffer.state.text.contains("hello world"))
    assert(!m3.activeBuffer.dirty)

  test("the OpenPath dialog takes pasted text and emoji"):
    val name = "caf\u00e9-\ud83d\ude80.txt"
    Files.writeString(tmpDir.resolve(name), "found")
    val keys = List(
      KeySim.ctrl('O'),
      InputKey.Paste(tmpDir.toAbsolutePath.toString + "/caf\u00e9-\n"),
      InputKey.Supplementary(0x1f600),
      KeySim.Backspace,
      InputKey.Supplementary(0x1f680),
      InputKey.Paste(".txt"),
      KeySim.Enter
    )
    val m = keys.foldLeft(freshModel)(step)
    assert(m.activeBuffer.name == name)
    assert(m.activeBuffer.state.text == "found")

  test("Esc cancels the OpenPath dialog and leaves buffers untouched"):
    val m  = freshModel
    val m1 = step(m, KeySim.ctrl('O'))
    val m2 = step(m1, KeySim.char('x'))
    val m3 = step(m2, KeySim.Escape)
    assert(m3.dialog.isEmpty)
    assert(m3.buffers.size == 1)

  test("Ctrl+S on an untitled buffer keeps the dirty flag and reports an error"):
    val m  = freshModel
    val m1 = "abc".foldLeft(m)((acc, c) => step(acc, KeySim.char(c)))
    val m2 = step(m1, KeySim.ctrl('S'))
    assert(m2.activeBuffer.dirty, "untitled buffers can't save → dirty stays true")
    assert(m2.status.contains("untitled"))

  test("Ctrl+S on an opened buffer writes the file and clears the dirty flag"):
    // Open the existing test file first.
    val m       = freshModel
    val m1      = step(m, KeySim.ctrl('O'))
    val pathStr = tmpDir.resolve("hello.txt").toAbsolutePath.toString
    val m2      = pathStr.foldLeft(m1)((acc, c) => step(acc, KeySim.char(c)))
    val m3      = step(m2, KeySim.Enter)
    // Make a tiny edit.
    val m4 = step(m3, KeySim.char('!'))
    assert(m4.activeBuffer.dirty)
    val m5 = step(m4, KeySim.ctrl('S'))
    assert(!m5.activeBuffer.dirty)
    val onDisk = Files.readString(tmpDir.resolve("hello.txt"))
    assert(onDisk.contains("!"), s"expected file to contain edit '!', got: ${onDisk.take(60)}")

  test("saving keeps the line endings of the file"):
    val file = tmpDir.resolve("endings.txt")
    for eol <- List("\r\n", "\n") do
      Files.writeString(file, s"one${eol}two$eol")
      val keys = List(KeySim.ctrl('O'), InputKey.Paste(file.toString), KeySim.Enter, KeySim.char('!'), KeySim.ctrl('S'))
      val m    = keys.foldLeft(freshModel)(step)
      assert(!m.activeBuffer.dirty)
      assert(Files.readString(file) == s"one${eol}two$eol!")

  // ---- Quit handling ------------------------------------------------------

  test("Ctrl+Q with no dirty buffers exits immediately via the App"):
    val d = TuiTestDriver(EditorApp.App, width = 80, height = 24)
    d.init()
    d.send(EditorApp.Msg.KeyPressed(KeySim.ctrl('Q')))
    assert(d.exited, "Ctrl+Q should exit when nothing's dirty")

  test("Ctrl+Q with a dirty buffer opens a confirm dialog instead of quitting"):
    val d = TuiTestDriver(EditorApp.App, width = 80, height = 24)
    d.init()
    d.send(EditorApp.Msg.KeyPressed(KeySim.char('x'))) // mark dirty
    d.send(EditorApp.Msg.KeyPressed(KeySim.ctrl('Q')))
    assert(!d.exited)
    assert(d.model.dialog.exists(_.isInstanceOf[EditorApp.Dialog.ConfirmQuit]))

  test("ConfirmQuit dialog: Tab flips focus, Enter on Yes closes the dialog and quits"):
    val d = TuiTestDriver(EditorApp.App, width = 80, height = 24)
    d.init()
    d.send(EditorApp.Msg.KeyPressed(KeySim.char('x')))
    d.send(EditorApp.Msg.KeyPressed(KeySim.ctrl('Q')))
    // Initial yesFocused = false; Tab → true.
    d.send(EditorApp.Msg.KeyPressed(KeySim.Tab))
    d.send(EditorApp.Msg.KeyPressed(KeySim.Enter))
    assert(d.model.dialog.isEmpty)
    assert(d.model.status == "quit")
    assert(d.exited)

  List('C', 'Q').foreach { quitKey =>
    test(s"Ctrl+$quitKey in a dialog quits as in the main view, and never past unsaved changes"):
      def press(keys: InputKey*): TuiTestDriver[EditorApp.Model, EditorApp.Msg] =
        val d = TuiTestDriver(EditorApp.App, width = 80, height = 24)
        d.init()
        keys.foreach(k => d.send(EditorApp.Msg.KeyPressed(k)))
        d
      val quit = KeySim.ctrl(quitKey)
      val ask  = Some(EditorApp.Dialog.ConfirmQuit(yesFocused = false, dirtyCount = 1))
      assert(press(KeySim.ctrl('O'), quit).exited)

      val opening = press(KeySim.char('x'), KeySim.ctrl('O'), quit)
      assert(!opening.exited)
      assert(opening.model.dialog == ask)

      // With the question already open, it stays open and goes back to "No".
      val asked = press(KeySim.char('x'), quit, KeySim.Tab, quit)
      assert(!asked.exited)
      assert(asked.model.dialog == ask)
  }

  test("Menu File → Quit exits when nothing is dirty and confirms otherwise"):
    def quitViaMenu(before: InputKey*): TuiTestDriver[EditorApp.Model, EditorApp.Msg] =
      val d = TuiTestDriver(EditorApp.App, width = 80, height = 24)
      d.init()
      // F2 focuses the bar, Enter opens File, Up wraps to its last item (Quit).
      (before ++ Seq(KeySim.f(2), KeySim.Enter, KeySim.ArrowUp, KeySim.Enter))
        .foreach(k => d.send(EditorApp.Msg.KeyPressed(k)))
      d
    assert(quitViaMenu().exited)
    val dirty = quitViaMenu(KeySim.char('x'))
    assert(!dirty.exited)
    assert(dirty.model.dialog.exists(_.isInstanceOf[EditorApp.Dialog.ConfirmQuit]))

  // ---- Menu integration --------------------------------------------------

  test("F2 moves focus to the menu bar; Esc returns to the editor"):
    val m  = freshModel
    val m1 = step(m, KeySim.f(2))
    assert(m1.focus == EditorApp.Focus.Menu)
    val m2 = step(m1, KeySim.Escape)
    assert(m2.focus == EditorApp.Focus.Editor)
    def textFocused(m: EditorApp.Model) = Semantic.of(EditorApp.App.view(m)).map(_.focused)
    assert(List(m, m1, m2).map(textFocused) == List(List(true), List(false), List(true)))

  test("Menu File → New picks the Msg via MenuBar.handleKey and creates a buffer"):
    val m  = freshModel
    val m1 = step(m, KeySim.f(2))   // focus menu
    val m2 = step(m1, KeySim.Enter) // open File menu, cursor at item 0 (New)
    val m3 = step(m2, KeySim.Enter) // pick New
    assert(m3.buffers.size == 2)
    assert(m3.focus == EditorApp.Focus.Editor)

  // ---- Context menu ------------------------------------------------------

  private def driver(keys: InputKey*): TuiTestDriver[EditorApp.Model, EditorApp.Msg] =
    val d = TuiTestDriver(EditorApp.App, width = 80, height = 24)
    d.init()
    keys.foreach(k => d.send(EditorApp.Msg.KeyPressed(k)))
    d

  private val rightClick = MouseSim.clickPair(40, 10, MouseButton.Right)

  test("F3 and a right-click open the context menu; Esc and a click outside close it"):
    for
      open  <- List(Seq(KeySim.f(3)), rightClick)
      close <- List(Seq(KeySim.Escape), MouseSim.clickPair(70, 3), MouseSim.clickPair(70, 3, MouseButton.Right))
      focus <- List(Nil, Seq(KeySim.f(2))) // editor, menu bar
    do
      val before = driver(focus*)
      val opened = driver((focus ++ open)*)
      assert(opened.findAll(Role.TextField).isEmpty)
      assert(opened.find(Role.MenuItem, "Save").selected)
      val closed = driver((focus ++ open ++ close)*)
      assert(closed.model.focus == before.model.focus)
      assert(closed.semantics == before.semantics)

  test("context menu items act on the current buffer, by key and by click"):
    val byKey = driver(KeySim.char('x'), KeySim.f(3), KeySim.End, KeySim.Enter)
    assert(byKey.model.dialog.isEmpty)
    assert(byKey.model.activeBuffer.state.text == "")
    // The menu opens below the clicked cell: border at row 11, then Save, Close, Clear.
    val byClick = driver((KeySim.char('x') +: rightClick) ++ MouseSim.clickPair(42, 13)*)
    assert(byClick.model.dialog.contains(EditorApp.Dialog.ConfirmClose(yesFocused = false)))

  test("Ctrl+Q quits from the context menu"):
    assert(driver(KeySim.f(3), KeySim.ctrl('Q')).exited)

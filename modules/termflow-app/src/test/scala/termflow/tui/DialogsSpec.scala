package termflow.tui

import org.scalatest.funsuite.AnyFunSuite

import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.Paths

class DialogsSpec extends AnyFunSuite:

  given Theme = Theme.dark

  // --- semantics -----------------------------------------------------------

  private def semanticOf(o: Overlay): Semantic =
    Semantic.of(RootNode(80, 24, Nil, None, overlays = List(o))) match
      case List(dialog) => dialog
      case other        => fail(s"expected one dialog, got $other")

  private def button(label: String, focused: Boolean) = Semantic(Role.Button, label, focused = focused)

  test("message and confirm describe the dialog, its text and its buttons"):
    assert(
      semanticOf(Dialogs.confirm("Delete it?")) ==
        Semantic(
          Role.Dialog,
          "Confirm",
          Some("Delete it?"),
          focused = true,
          children = List(button("Yes", focused = false), button("No", focused = true))
        )
    )

  test("textInput describes its field and buttons"):
    assert(
      semanticOf(Dialogs.textInput("Login", "User:", "alice")).children ==
        List(
          Semantic(Role.TextField, "User:", Some("alice")),
          button("OK", focused = true),
          button("Cancel", focused = false)
        )
    )

  test("listSelect describes the visible rows with their real positions"):
    val list = semanticOf(
      Dialogs.listSelect("Pick", (1 to 20).map(i => s"i$i"), selectedIndex = 9, maxVisible = 3)
    ).children.head
    assert(list.role == Role.List)
    assert(list.children.map(_.label) == List("i9", "i10", "i11"))
    assert(list.children.map(_.position) == List(Some((9, 20)), Some((10, 20)), Some((11, 20))))
    assert(list.children.map(_.selected) == List(false, true, false))

  test("fileDialog describes the path and the entries"):
    val entries = Vector(Dialogs.FileEntry.Parent, Dialogs.FileEntry.File("a.txt", 3L))
    val dialog  = semanticOf(Dialogs.fileDialog("Open", java.nio.file.Path.of("dir"), entries, selectedIndex = 1))
    assert(dialog.value.contains("dir"))
    assert(dialog.children.head.children.map(s => (s.label, s.selected)) == List(("..", false), ("a.txt", true)))
    assert(dialog.children.tail == List(button("Open", focused = true), button("Cancel", focused = false)))

  test("actionList, waiting and the keymap help describe themselves"):
    val actions = semanticOf(Dialogs.actionList("Do", List(Dialogs.Choice("Copy", true), Dialogs.Choice("Cut", false))))
    assert(actions.children == List(button("Copy", focused = true), button("Cut", focused = false)))

    val waiting = semanticOf(Dialogs.waiting("Busy", "Loading", tick = 0L, cancelLabel = Some("Stop")))
    assert(waiting.value.contains("Loading"))
    assert(waiting.children == List(button("Stop", focused = true)))

    val help = semanticOf(KeymapHelp.overlay("Keys", ChordKeymap[Int](Map.empty), _.toString))
    assert(help == Semantic(Role.Dialog, "Keys", focused = true))

  test("Dialogs.confirm produces a centred modal overlay") {
    val o = Dialogs.confirm("Delete file?")
    assert(o.position == OverlayPosition.Centered)
    assert(o.inputCapture == InputCapture.Modal)
    assert(o.input.isEmpty)
    assert(o.width >= 40)
    assert(o.height >= 7)
  }

  test("Dialogs.confirm respects yesFocused for button highlight") {
    val noFocused  = Dialogs.confirm("Sure?", yesFocused = false)
    val yesFocused = Dialogs.confirm("Sure?", yesFocused = true)
    assert(stringForm(noFocused).contains("[ No ]"))
    assert(stringForm(yesFocused).contains("[ Yes ]"))
  }

  test("Dialogs.confirm honours custom labels and title") {
    val o = Dialogs.confirm(
      "Continue?",
      title = "Are you sure",
      yesLabel = "Proceed",
      noLabel = "Abort"
    )
    val s = stringForm(o)
    assert(s.contains("Are you sure"))
    assert(s.contains("Proceed"))
    assert(s.contains("Abort"))
  }

  test("Dialogs.message wraps title, body lines, and choices") {
    val o = Dialogs.message(
      title = "Update available",
      body = List("A new version is ready.", "Install now?"),
      choices = List(Dialogs.Choice("Later", focused = false), Dialogs.Choice("Install", focused = true))
    )
    val s = stringForm(o)
    assert(s.contains("Update available"))
    assert(s.contains("A new version is ready."))
    assert(s.contains("Install now?"))
    assert(s.contains("Later"))
    assert(s.contains("[ Install ]"))
  }

  test("a confirm dialog actually composites as a modal over a base RootNode") {
    val baseRoot = RootNode(
      width = 80,
      height = 24,
      children = List(TextNode(XCoord(2), YCoord(2), List(Text("background", Style())))),
      input = Some(InputNode(XCoord(2), YCoord(20), prompt = "x", style = Style(), cursor = 1))
    )
    val withDialog = baseRoot.copy(overlays = List(Dialogs.confirm("OK to proceed?")))
    val frame      = AnsiRenderer.buildFrame(withDialog)
    val rendered   = (0 until frame.height).map(r => frame.cells(r).map(_.ch).mkString).mkString("\n")
    assert(rendered.contains("OK to proceed?"))
    assert(frame.cursor.isEmpty, "modal dialog must take the cursor away from the base view")
  }

  // ---- Dialogs.textInput ---------------------------------------------------

  test("Dialogs.textInput places the value in an InputNode the dialog owns") {
    val o = Dialogs.textInput(title = "Rename", prompt = "New name:", value = "draft")
    assert(o.inputCapture == InputCapture.Modal)
    assert(o.input.isDefined, "textInput must own its own input")
    val in = o.input.get
    assert(in.prompt == "draft")
    assert(in.cursor == 5, s"default cursor should sit at end, got ${in.cursor}")
  }

  test("Dialogs.textInput pins a fixed prefix at the left of the viewport") {
    val o  = Dialogs.textInput(title = "Path", prompt = "Path:", value = "src", prefix = "> ")
    val in = o.input.get
    assert(in.prompt.startsWith("> "), "prefix should appear in the rendered prompt")
    assert(in.prefixLength == 2, s"prefixLength should match prefix size, got ${in.prefixLength}")
    // Cursor accounts for prefix when no explicit cursor is supplied.
    assert(in.cursor == "> ".length + "src".length)
  }

  test("Dialogs.textInput renders OK/Cancel and respects okFocused") {
    val okFocused     = Dialogs.textInput("Edit", "Text:", value = "")
    val cancelFocused = Dialogs.textInput("Edit", "Text:", value = "", okFocused = false)
    assert(stringForm(okFocused).contains("[ OK ]"))
    assert(stringForm(cancelFocused).contains("[ Cancel ]"))
  }

  test("Dialogs.textInput honours custom labels") {
    val o = Dialogs.textInput("Save?", "File:", value = "x", okLabel = "Save", cancelLabel = "Discard")
    val s = stringForm(o)
    assert(s.contains("Save"))
    assert(s.contains("Discard"))
  }

  // ---- Dialogs.listSelect --------------------------------------------------

  test("Dialogs.listSelect highlights the selected row and renders all items when small") {
    val o = Dialogs.listSelect(
      title = "Pick a fruit",
      items = Seq("apple", "banana", "cherry"),
      selectedIndex = 1
    )
    assert(o.inputCapture == InputCapture.Modal)
    assert(o.input.isEmpty, "listSelect has no live input")
    val s = stringForm(o)
    assert(s.contains("apple"))
    assert(s.contains("banana"))
    assert(s.contains("cherry"))
    assert(s.contains("▸ banana"), s"selected row must carry the marker, got: $s")
  }

  test("Dialogs.listSelect clamps an out-of-range selectedIndex to a visible highlight") {
    // selectedIndex past the end (e.g. the list shrank before the app
    // re-clamped) must still highlight a row, not render nothing selected.
    val o = Dialogs.listSelect(title = "Pick", items = Seq("apple", "banana", "cherry"), selectedIndex = 9)
    val s = stringForm(o)
    assert(s.contains("▸ cherry"), s"out-of-range selection should clamp to last row, got: $s")
  }

  test("Dialogs.listSelect scrolls so the selected row stays visible") {
    val items = (1 to 30).map(i => s"item-$i")
    val o     = Dialogs.listSelect(title = "Long list", items = items, selectedIndex = 25, maxVisible = 6)
    val s     = stringForm(o)
    assert(s.contains("item-25"), s"selected item must be in the rendered viewport, got: $s")
    assert(!s.contains("item-1 ") && !s.contains("item-2 "), "items above the scroll position should not appear")
  }

  test("Dialogs.listSelect with custom render callback formats each row") {
    final case class User(id: Int, name: String)
    val users = Seq(User(1, "alice"), User(2, "bob"))
    val o     = Dialogs.listSelect(title = "User", items = users, selectedIndex = 0, render = u => s"${u.id}:${u.name}")
    val s     = stringForm(o)
    assert(s.contains("1:alice"))
    assert(s.contains("2:bob"))
  }

  test("Dialogs.listSelectLayout exposes the same anchor math listSelect uses") {
    // Empty input: anchor=0, visibleCount=1 (always render at least one row).
    val empty = Dialogs.listSelectLayout(itemsSize = 0, selectedIndex = 0, maxVisible = 5)
    assert(empty.anchorIndex == 0)
    assert(empty.visibleCount == 1)

    // Small list fits entirely in the viewport — anchor stays at 0.
    val small = Dialogs.listSelectLayout(itemsSize = 3, selectedIndex = 1, maxVisible = 5)
    assert(small.anchorIndex == 0)
    assert(small.visibleCount == 3)

    // Long list, selection near the bottom — anchor scrolls to keep it visible.
    val long = Dialogs.listSelectLayout(itemsSize = 30, selectedIndex = 25, maxVisible = 6)
    assert(long.visibleCount == 6)
    assert(long.anchorIndex >= 25 - long.visibleCount + 1, "selection must be inside the visible window")
    assert(long.anchorIndex <= 25, "anchor must not skip past the selection")

    // firstRowOffset is documented as the panel-local Y of the first row;
    // listSelect renders rows at that Y, so the value should match.
    assert(long.firstRowOffset == 3)
  }

  test("Dialogs.listSelect handles an empty item list without exploding") {
    val o = Dialogs.listSelect(title = "Pick", items = Seq.empty[String], selectedIndex = 0)
    assert(o.height >= 5)
    val s = stringForm(o)
    assert(s.contains("Pick"))
    assert(s.contains("OK"))
  }

  // ---- Dialogs.actionList --------------------------------------------------

  test("Dialogs.actionList renders one row per action and highlights the focused one") {
    val o = Dialogs.actionList(
      title = "Edit",
      actions = List(
        Dialogs.Choice("Cut", focused = false),
        Dialogs.Choice("Copy", focused = true),
        Dialogs.Choice("Paste", focused = false)
      )
    )
    assert(o.input.isEmpty, "actionList has no live input")
    assert(o.inputCapture == InputCapture.Modal)
    val s = stringForm(o)
    assert(s.contains("Edit"))
    assert(s.contains("Cut") && s.contains("Copy") && s.contains("Paste"))
    // OK / Cancel are NOT part of an actionList — apps fire on selection.
    assert(!s.contains("[ OK ]"))
    assert(!s.contains("[ Cancel ]"))
  }

  test("Dialogs.actionList sizes width to its widest label") {
    val short = Dialogs.actionList("M", List(Dialogs.Choice("Hi", true), Dialogs.Choice("Bye", false)))
    val wide = Dialogs.actionList(
      "M",
      List(Dialogs.Choice("Open Recent…", true), Dialogs.Choice("Save As Encrypted Archive", false))
    )
    assert(wide.width > short.width)
  }

  test("Dialogs.actionList with empty actions still renders the title") {
    val o = Dialogs.actionList("Empty", List.empty)
    val s = stringForm(o)
    assert(s.contains("Empty"))
    assert(o.height >= 5)
  }

  // ---- Dialogs.waiting -----------------------------------------------------

  test("Dialogs.waiting picks the spinner frame from the tick (modulo)") {
    val frames = Vector("A", "B", "C")
    val o0     = Dialogs.waiting("Loading", "fetching…", tick = 0L, frames = frames)
    val o1     = Dialogs.waiting("Loading", "fetching…", tick = 1L, frames = frames)
    val o4     = Dialogs.waiting("Loading", "fetching…", tick = 4L, frames = frames) // wraps to "B"
    assert(stringForm(o0).contains("A fetching"))
    assert(stringForm(o1).contains("B fetching"))
    assert(stringForm(o4).contains("B fetching"))
  }

  test("Dialogs.waiting falls back to the default spinner when frames is empty") {
    val o = Dialogs.waiting("Loading", "still working", tick = 0L, frames = Vector.empty)
    val s = stringForm(o)
    assert(Dialogs.defaultSpinnerFrames.exists(f => s.contains(s"$f still working")))
  }

  test("Dialogs.waiting omits the action row by default and renders one when cancelLabel is set") {
    val plain      = Dialogs.waiting("Working", "saving…", tick = 0L)
    val cancelable = Dialogs.waiting("Working", "saving…", tick = 0L, cancelLabel = Some("Stop"))
    assert(plain.height == 5)
    assert(cancelable.height == 7)
    assert(stringForm(cancelable).contains("[ Stop ]"))
  }

  test("Dialogs.waiting with negative tick still picks a valid frame (no exception)") {
    val o = Dialogs.waiting("…", "going backwards", tick = -1L, frames = Vector("X", "Y", "Z"))
    val s = stringForm(o)
    assert(
      s.contains("Z going backwards") || s.contains("Y going backwards") || s.contains("X going backwards"),
      s"expected one of X/Y/Z prefixed frames, got: $s"
    )
  }

  // ---- Dialogs.fileDialog / directoryDialog -------------------------------

  test("Dialogs.fileDialog renders the path, entries, and OK/Cancel") {
    val o = Dialogs.fileDialog(
      title = "Open file",
      currentPath = Paths.get("/tmp/example"),
      entries = Seq(
        Dialogs.FileEntry.Parent,
        Dialogs.FileEntry.Directory("docs"),
        Dialogs.FileEntry.File("README.md", 1234L)
      ),
      selectedIndex = 1
    )
    assert(o.inputCapture == InputCapture.Modal)
    assert(o.input.isEmpty)
    val s = stringForm(o)
    assert(s.contains("Open file"))
    assert(s.contains("/tmp/example"))
    assert(s.contains(".."))
    assert(s.contains("docs"))
    assert(s.contains("README.md"))
    assert(s.contains("[ Open ]"))
    assert(s.contains("Cancel"))
  }

  test("Dialogs.fileDialog highlights the selected row with a marker") {
    val o = Dialogs.fileDialog(
      title = "Open",
      currentPath = Paths.get("/x"),
      entries = Seq(
        Dialogs.FileEntry.Parent,
        Dialogs.FileEntry.Directory("a"),
        Dialogs.FileEntry.Directory("b")
      ),
      selectedIndex = 2
    )
    val s = stringForm(o)
    // Selection marker is "▸ " followed by the directory glyph and name.
    assert(s.contains("▸"), s"expected selection marker, got: $s")
    // The selected row should hold the "b" name; "a" should not be marked.
    val bIdx      = s.indexOf("b/")
    val markerIdx = s.lastIndexOf("▸")
    assert(bIdx > 0 && markerIdx > 0 && markerIdx < bIdx)
  }

  test("Dialogs.fileDialog renders sizes for files when showSizes is on (default)") {
    val o = Dialogs.fileDialog(
      title = "Pick",
      currentPath = Paths.get("/x"),
      entries = Seq(Dialogs.FileEntry.File("big.bin", 5L * 1024 * 1024)),
      selectedIndex = 0
    )
    val s = stringForm(o)
    assert(s.contains("big.bin"))
    assert(s.contains("MB"), s"expected size column with MB unit, got: $s")
  }

  test("Dialogs.fileDialog with showSizes=false omits the size column") {
    val o = Dialogs.fileDialog(
      title = "Pick",
      currentPath = Paths.get("/x"),
      entries = Seq(Dialogs.FileEntry.File("big.bin", 5L * 1024 * 1024)),
      selectedIndex = 0,
      showSizes = false
    )
    val s = stringForm(o)
    assert(s.contains("big.bin"))
    assert(!s.contains("MB"))
  }

  test("Dialogs.fileDialog is wide enough for a long path") {
    val path = "/a/very/very/very/very/very/very/very/very/long/path/to/somewhere"
    val o    = Dialogs.fileDialog("Open", Paths.get(path), entries = Seq.empty, selectedIndex = 0)
    assert(stringForm(o).contains(path))
  }
  test("Dialogs.fileDialog and directoryDialog are wide enough for long names") {
    val name = "customer-reports-for-the-december-2026-final-review"
    val file = Dialogs.FileEntry.File(name, 1023L * 1024) // "1023 KB", the longest size text
    val dir  = Dialogs.FileEntry.Directory(name)
    val path = Paths.get("/x")
    assert(stringForm(Dialogs.fileDialog("Open", path, Seq(file), selectedIndex = 0)).contains(s"$name "))
    assert(stringForm(Dialogs.directoryDialog("Open", path, Seq(dir), selectedIndex = 0)).contains(s"$name/"))
  }
  test("Dialogs.fileDialog scrolls so the selected entry stays visible") {
    val many = (1 to 30).map(i => Dialogs.FileEntry.File(s"file-$i.txt", i.toLong))
    val o = Dialogs.fileDialog(
      title = "Pick",
      currentPath = Paths.get("/x"),
      entries = many,
      selectedIndex = 25,
      maxVisible = 5
    )
    val s = stringForm(o)
    assert(s.contains("file-25.txt"), s"selected file must be visible, got: $s")
    assert(!s.contains("file-1.txt") && !s.contains("file-2.txt"))
  }

  test("Dialogs.fileDialog handles an empty entry list without exploding") {
    val o = Dialogs.fileDialog(
      title = "Empty",
      currentPath = Paths.get("/x"),
      entries = Seq.empty,
      selectedIndex = 0
    )
    val s = stringForm(o)
    assert(s.contains("Empty"))
    assert(s.contains("[ Open ]"))
  }

  test("Dialogs.directoryDialog defaults okLabel to Select and hides sizes") {
    val o = Dialogs.directoryDialog(
      title = "Choose dir",
      currentPath = Paths.get("/x"),
      entries = Seq(Dialogs.FileEntry.Parent, Dialogs.FileEntry.Directory("docs")),
      selectedIndex = 1
    )
    val s = stringForm(o)
    assert(s.contains("[ Select ]"))
    assert(s.contains("docs"))
  }

  test("Dialogs.fileDialogLayout exposes the same anchor math as fileDialog") {
    val empty = Dialogs.fileDialogLayout(entriesSize = 0, selectedIndex = 0, maxVisible = 5)
    assert(empty.anchorIndex == 0)
    assert(empty.visibleCount == 1)

    val small = Dialogs.fileDialogLayout(entriesSize = 3, selectedIndex = 1, maxVisible = 5)
    assert(small.anchorIndex == 0)
    assert(small.visibleCount == 3)

    val long = Dialogs.fileDialogLayout(entriesSize = 30, selectedIndex = 25, maxVisible = 6)
    assert(long.visibleCount == 6)
    assert(long.anchorIndex >= 25 - long.visibleCount + 1)
    assert(long.anchorIndex <= 25)
    assert(long.firstRowOffset == 4)
  }

  test("Dialogs.FileEntry.displayName formats directories with a trailing slash") {
    assert((Dialogs.FileEntry.Parent: Dialogs.FileEntry).displayName == "..")
    assert((Dialogs.FileEntry.Directory("src"): Dialogs.FileEntry).displayName == "src/")
    assert((Dialogs.FileEntry.File("README.md", 0L): Dialogs.FileEntry).displayName == "README.md")
  }

  test("Dialogs.FileEntry.isDirectory distinguishes directories from files") {
    assert((Dialogs.FileEntry.Parent: Dialogs.FileEntry).isDirectory)
    assert((Dialogs.FileEntry.Directory("x"): Dialogs.FileEntry).isDirectory)
    assert(!(Dialogs.FileEntry.File("x", 0L): Dialogs.FileEntry).isDirectory)
  }

  // ---- Dialogs.listEntries -------------------------------------------------

  test("Dialogs.listEntries lists directories first then files, sorted alphabetically") {
    val tmp = Files.createTempDirectory("dialogs-spec-")
    try
      Files.createDirectory(tmp.resolve("zeta"))
      Files.createDirectory(tmp.resolve("alpha"))
      Files.writeString(tmp.resolve("readme.txt"), "hello")
      Files.writeString(tmp.resolve("aaa.bin"), "x")
      val res = Dialogs.listEntries(tmp).getOrElse(fail("listEntries failed"))
      // The first entry is the parent sentinel.
      assert(res.head == Dialogs.FileEntry.Parent)
      val names = res.tail.map(_.displayName)
      // Directories first (alphabetical), then files (alphabetical).
      assert(names == Vector("alpha/", "zeta/", "aaa.bin", "readme.txt"))
    finally deleteRecursively(tmp)
  }

  test("Dialogs.listEntries excludes dotfiles by default and includes them when requested") {
    val tmp = Files.createTempDirectory("dialogs-spec-")
    try
      Files.writeString(tmp.resolve("visible.txt"), "x")
      Files.writeString(tmp.resolve(".hidden"), "y")
      val def_ = Dialogs.listEntries(tmp).getOrElse(fail())
      assert(def_.exists(_.displayName == "visible.txt"))
      assert(!def_.exists(_.displayName == ".hidden"))
      val all = Dialogs.listEntries(tmp, showHidden = true).getOrElse(fail())
      assert(all.exists(_.displayName == ".hidden"))
    finally deleteRecursively(tmp)
  }

  test("Dialogs.listEntries surfaces an Unexpected error when the path is not a directory") {
    val tmp = Files.createTempFile("dialogs-spec-", ".txt")
    try
      val res = Dialogs.listEntries(tmp)
      assert(res.isLeft)
      res.swap.foreach {
        case TermFlowError.Unexpected(_, _) => succeed
        case other                          => fail(s"unexpected error type: $other")
      }
    finally
      val _ = Files.deleteIfExists(tmp)
      ()
  }

  test("Dialogs.formatSize renders bytes / KB / MB and stays under five characters of digits") {
    assert(Dialogs.formatSize(0L) == "0 B")
    assert(Dialogs.formatSize(512L) == "512 B")
    val oneKb = Dialogs.formatSize(1024L)
    assert(oneKb.endsWith("KB") && oneKb.startsWith("1"))
    val oneMb = Dialogs.formatSize(1024L * 1024L)
    assert(oneMb.endsWith("MB"))
    val twoGb = Dialogs.formatSize(2L * 1024 * 1024 * 1024)
    assert(twoGb.endsWith("GB"))
  }

  // ---- wide text ----------------------------------------------------------

  /** Visible text must end left of the right border column. */
  private def assertInsideBox(o: Overlay): Unit =
    o.children.foreach {
      case TextNode(x, _, runs, _) =>
        val text = runs.map(_.txt).mkString
        val end  = x.value + WCWidth.stringWidth(text) - 1
        assert(end < o.width, s"[$text] ends at column $end of a ${o.width}-column dialog")
      case _ => ()
    }

  test("dialogs size themselves to wide text in display cells") {
    val wide    = "中" * 30
    val choices = List(Dialogs.Choice(wide, focused = true), Dialogs.Choice("🎉", focused = false))
    val dialogs = List(
      Dialogs.message("T", List(wide), Nil)                                              -> 64,
      Dialogs.message(wide, Nil, Nil)                                                    -> 65,
      Dialogs.message("T", Nil, choices)                                                 -> 76,
      Dialogs.textInput(wide, "P", "")                                                   -> 65,
      Dialogs.textInput("T", wide, "")                                                   -> 64,
      Dialogs.textInput("T", "P", wide)                                                  -> 68,
      Dialogs.listSelect(wide, List("a"), 0)                                             -> 65,
      Dialogs.listSelect("T", List(wide), 0)                                             -> 66,
      Dialogs.actionList(wide, Nil)                                                      -> 65,
      Dialogs.actionList("T", choices)                                                   -> 66,
      Dialogs.waiting(wide, "B", 0L)                                                     -> 65,
      Dialogs.waiting("T", wide, 0L)                                                     -> 68,
      Dialogs.fileDialog(wide, Paths.get("/"), Nil, 0)                                   -> 65,
      Dialogs.fileDialog("T", Paths.get("/"), List(Dialogs.FileEntry.File(wide, 1L)), 0) -> 78
    )
    dialogs.zipWithIndex.foreach { case ((o, width), i) =>
      assert(o.width == width, s"dialog $i")
      assertInsideBox(o)
    }
  }

  test("a title that decides the width leaves the top-right corner intact") {
    val o     = Dialogs.message("t" * 50, Nil, Nil)
    val frame = AnsiRenderer.buildFrame(RootNode(o.width, o.height, o.children, None))
    assert(frame.cells(0).map(_.ch).mkString.endsWith("t ┐"))
  }

  test("Dialogs.textInput keeps cursor and prefix as UTF-16 offsets") {
    val in = Dialogs.textInput("T", "P", "中🎉", prefix = "名 ").input.get
    assert(in.cursor == 5)
    assert(in.prefixLength == 2)
  }

  test("Dialogs.fileDialog shows wide paths and names in full") {
    val name = "中" * 40
    val path = Dialogs.fileDialog("T", Paths.get("/" + name), Nil, 0)
    assert(stringForm(path).contains(s"Path: /$name["))
    val row = Dialogs.fileDialog("T", Paths.get("/"), List(Dialogs.FileEntry.File(name + "a", 1023L * 1024)), 0)
    assert(stringForm(row).contains(s"▸   ${name}a  1023 KB"))
    assertInsideBox(path)
    assertInsideBox(row)
  }

  private def deleteRecursively(p: Path): Unit =
    if Files.isDirectory(p) then
      val s = Files.newDirectoryStream(p)
      try s.iterator().forEachRemaining(deleteRecursively)
      finally s.close()
    Files.deleteIfExists(p)
    ()

  // ---- helper: walk an overlay's tree into a flat string for assertions ---

  private def stringForm(o: Overlay): String =
    val sb = new StringBuilder
    o.children.foreach(walk(_, sb))
    o.input.foreach(in => sb.append(in.prompt))
    sb.toString

  private def walk(v: VNode, sb: StringBuilder): Unit = v match
    case TextNode(_, _, runs, _)                => runs.foreach(t => sb.append(t.txt))
    case BoxNode(_, _, _, _, children, _, _, _) => children.foreach(walk(_, sb))
    case _                                      => ()

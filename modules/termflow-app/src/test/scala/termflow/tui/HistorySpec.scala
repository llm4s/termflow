package termflow.tui

import org.scalatest.Assertion
import org.scalatest.funsuite.AnyFunSuite
import termflow.tui.KeyDecoder.InputKey
import termflow.tui.TuiPrelude.*

class HistorySpec extends AnyFunSuite:

  final private class StubStore(initial: Vector[String] = Vector.empty) extends HistoryStore:
    private val buf                 = scala.collection.mutable.ArrayBuffer.from(initial)
    def load(): Vector[String]      = buf.toVector
    def append(entry: String): Unit = buf += entry
    def contents: Vector[String]    = buf.toVector

  private def renderLine(state: PromptHistory.State): String =
    Prompt.render(state.prompt)

  private def toMsg(line: PromptLine): Result[String] =
    Right(line.value)

  private def step(
    state: PromptHistory.State,
    key: InputKey
  ): (PromptHistory.State, Option[Cmd[String]]) =
    PromptHistory.handleKey[String](state, key)(toMsg)

  test("ArrowUp navigates backward through history and ArrowDown restores current line"):
    val store = new StubStore(Vector("one", "two"))
    val start = PromptHistory.initial(store)

    val (afterUp1, _) = step(start, InputKey.ArrowUp)
    assert(renderLine(afterUp1) == "two")

    val (afterUp2, _) = step(afterUp1, InputKey.ArrowUp)
    assert(renderLine(afterUp2) == "one")

    val (afterDown, _) = step(afterUp2, InputKey.ArrowDown)
    assert(renderLine(afterDown) == "two")

    val (restoreCurrent, _) = step(afterDown, InputKey.ArrowDown)
    assert(renderLine(restoreCurrent) == "")

  test("Enter appends to history and emits a GCmd"):
    val store = new StubStore()
    val start = PromptHistory.initial(store)

    val (withChar, _)        = step(start, InputKey.CharKey('x'))
    val (afterEnter, cmdOpt) = step(withChar, InputKey.Enter)

    assert(cmdOpt.contains(Cmd.GCmd("x")))
    assert(renderLine(afterEnter) == "")
    assert(store.contents.contains("x"))

  test("Prefix search uses typed prefix when navigating with ArrowUp"):
    val store = new StubStore(Vector("foo", "bar", "fizz"))
    val start = PromptHistory.initial(store)

    val (typedF, _)   = step(start, InputKey.CharKey('f'))
    val (afterUp1, _) = step(typedF, InputKey.ArrowUp)
    assert(renderLine(afterUp1) == "fizz") // last matching prefix f

    val (afterUp2, _) = step(afterUp1, InputKey.ArrowUp)
    assert(renderLine(afterUp2) == "foo") // next match with same prefix

    val (afterDown, _) = step(afterUp2, InputKey.ArrowDown)
    assert(renderLine(afterDown) == "fizz") // back down within prefix matches

  test("ArrowUp on empty history is a no-op"):
    val store        = new StubStore(Vector.empty)
    val start        = PromptHistory.initial(store)
    val (after, cmd) = step(start, InputKey.ArrowUp)
    assert(cmd.isEmpty)
    assert(renderLine(after).isEmpty)
    assert(after.index.isEmpty)

  test("Enter with empty line does not append to history"):
    val store       = new StubStore()
    val start       = PromptHistory.initial(store)
    val (_, cmdOpt) = step(start, InputKey.Enter)
    assert(cmdOpt.contains(Cmd.GCmd("")))
    assert(store.contents.isEmpty)

  test("FileHistoryStore respects maxEntries and round-trips"):
    import java.nio.file.Files
    val tmp   = Files.createTempDirectory("history-test")
    val path  = tmp.resolve("hist.log")
    val store = FileHistoryStore(path, maxEntries = 2)
    store.append("one")
    store.append("two")
    store.append("three")
    assert(store.load() == Vector("two", "three"))
    Files.deleteIfExists(path)
    Files.deleteIfExists(tmp)

  test("FileHistoryStore creates parent directories when missing"):
    import java.nio.file.Files
    val tmp    = Files.createTempDirectory("history-missing-parent")
    val parent = tmp.resolve("nested")
    val path   = parent.resolve("hist.log")
    val store  = FileHistoryStore(path, maxEntries = 10)

    assert(!Files.exists(parent))
    store.append("entry")

    assert(Files.exists(parent))
    assert(store.load().contains("entry"))

    Files.deleteIfExists(path)
    Files.deleteIfExists(parent)
    Files.deleteIfExists(tmp)

  private def withHistoryFile(content: Array[Byte])(body: java.nio.file.Path => Assertion): Assertion =
    import java.nio.file.Files
    val path = Files.createTempFile("history-test", ".log")
    try
      Files.write(path, content)
      body(path)
    finally Files.deleteIfExists(path): Unit

  // 0xff is never valid in UTF-8.
  private val damaged: Array[Byte] =
    "one\ncaf\u00e9\nb".getBytes("UTF-8") ++ Array(0xff.toByte) ++ "d\nfour\n".getBytes("UTF-8")

  test("FileHistoryStore loads the other entries when one has an invalid byte"):
    withHistoryFile(damaged) { path =>
      assert(FileHistoryStore(path).load() == Vector("one", "caf\u00e9", "b\ufffdd", "four"))
    }

  test("FileHistoryStore append after a damaged load keeps the bytes already in the file"):
    import java.nio.file.Files
    withHistoryFile(damaged) { path =>
      val store = FileHistoryStore(path, maxEntries = 2)
      assert(store.load() == Vector("b\ufffdd", "four"))
      store.append("five")
      val expected = damaged ++ s"five${System.lineSeparator()}".getBytes("UTF-8")
      assert(Files.readAllBytes(path).sameElements(expected))
    }

  test("FileHistoryStore append after a failed read keeps the bytes already in the file"):
    import java.nio.file.Files
    withHistoryFile(damaged) { path =>
      val store = FileHistoryStore(path)
      assume(path.toFile.setReadable(false) && !Files.isReadable(path))
      assert(store.load().isEmpty)
      store.append("five")
      assert(path.toFile.setReadable(true))
      val expected = damaged ++ s"five${System.lineSeparator()}".getBytes("UTF-8")
      assert(Files.readAllBytes(path).sameElements(expected))
    }

  test("FileHistoryStore splits lines on LF, CRLF and CR only"):
    val cases = Vector(
      ""                                   -> Vector.empty,
      "\n"                                 -> Vector(""),
      "a\nb"                               -> Vector("a", "b"),
      "a\r\nb\r\n"                         -> Vector("a", "b"),
      "a\rb\r"                             -> Vector("a", "b"),
      "a\n\nb\n\n"                         -> Vector("a", "", "b", ""),
      "a\n\rb"                             -> Vector("a", "", "b"),
      "a\fb\u000bc\u0085d\u2028e\u2029f\n" -> Vector("a\fb\u000bc\u0085d\u2028e\u2029f")
    )
    cases.foreach { (content, expected) =>
      withHistoryFile(content.getBytes("UTF-8"))(path => assert(FileHistoryStore(path).load() == expected))
    }

  test("InMemoryHistoryStore respects maxEntries and trims blank input"):
    val store = InMemoryHistoryStore(initialEntries = Vector("one", "two"), maxEntries = 2)

    assert(store.load() == Vector("one", "two"))

    store.append("   ")
    assert(store.load() == Vector("one", "two"))

    store.append("three")
    assert(store.load() == Vector("two", "three"))

    store.append("  four  ")
    assert(store.load() == Vector("three", "four"))

  test("InMemoryHistoryStore tolerates concurrent append/load without corruption"):
    // Regression: the backing ArrayBuffer was unsynchronized, so concurrent
    // append vs. load could throw or corrupt state. Hammer it from several
    // threads and assert it neither throws nor exceeds maxEntries.
    val store = InMemoryHistoryStore(maxEntries = 50)
    val threads = (0 until 8).map { t =>
      new Thread(() => for i <- 0 until 500 do { store.append(s"e-$t-$i"); store.load(): Unit })
    }
    threads.foreach(_.start())
    threads.foreach(_.join())
    assert(store.load().size <= 50)

  test("Ctrl+C exits without appending history"):
    val store = new StubStore(Vector("one"))
    val start = PromptHistory.initial(store)
    val (next, cmd) = step(
      start.copy(prompt = Prompt.State(buffer = Vector('x'), cursor = 1)),
      InputKey.Ctrl('C')
    )

    assert(cmd.contains(Cmd.Exit))
    assert(Prompt.render(next.prompt).isEmpty)
    assert(next.index.isEmpty)
    assert(store.contents == Vector("one"))

  test("renderWithPrefix returns prefixed text and shifted cursor"):
    val store = new StubStore()
    val state = PromptHistory
      .initial(store)
      .copy(
        prompt = Prompt.State(buffer = Vector('a', 'b'), cursor = 1)
      )

    val rendered = PromptHistory.renderWithPrefix(state, "> ")
    assert(rendered.text == "> ab")
    assert(rendered.cursorIndex == 3)
    assert(rendered.prefixLength == 2)

package termflow.tui

import org.jline.terminal.Terminal
import org.jline.terminal.impl.LineDisciplineTerminal
import org.scalatest.funsuite.AnyFunSuite

import java.io.ByteArrayOutputStream
import java.io.Reader
import java.io.StringReader
import java.io.StringWriter
import java.io.Writer
import java.nio.charset.StandardCharsets

class TerminalBackendSpec extends AnyFunSuite:

  private def makeBackend(
    out: StringWriter = new StringWriter(),
    caps: Capabilities = Capabilities.default
  ): TerminalBackend =
    new TerminalBackend:
      override def reader: Reader             = new StringReader("")
      override def writer: Writer             = out
      override def width: Int                 = 10
      override def height: Int                = 5
      override def close(): Unit              = ()
      override def capabilities: Capabilities = caps

  test("default trait write delegates to the writer and flush flushes it"):
    val out     = new StringWriter()
    val backend = makeBackend(out = out)
    backend.write("hello")
    backend.flush()
    assert(out.toString == "hello")

  test("requestAttention is a no-op when notifications are Disabled"):
    val out = new StringWriter()
    val backend = makeBackend(
      out = out,
      caps = Capabilities.default.copy(notifications = NotificationKind.Disabled)
    )
    backend.requestAttention()
    assert(out.toString.isEmpty)

  test("requestAttention writes the BellOnly escape and flushes"):
    val out = new StringWriter()
    val backend = makeBackend(
      out = out,
      caps = Capabilities.default.copy(notifications = NotificationKind.BellOnly)
    )
    backend.requestAttention()
    assert(out.toString == "")

  test("notify writes the OSC envelope when notifications are enabled"):
    val out = new StringWriter()
    val backend = makeBackend(
      out = out,
      caps = Capabilities.default.copy(notifications = NotificationKind.ITerm2)
    )
    backend.notify("Build", "done")
    val written = out.toString
    assert(written.contains("Build: done"))
    assert(written.startsWith("]9;"))

  test("notify is a no-op when notifications are Disabled"):
    val out = new StringWriter()
    val backend = makeBackend(
      out = out,
      caps = Capabilities.default.copy(notifications = NotificationKind.Disabled)
    )
    backend.notify("Build", "done")
    assert(out.toString.isEmpty)

  test("raw mode delivers Ctrl+C, Ctrl+Z and Ctrl+\\ as input instead of signals"):
    val terminal = new LineDisciplineTerminal("test", "ansi", new ByteArrayOutputStream(), StandardCharsets.UTF_8)
    try
      JLineTerminalBackend.enterRawMode(terminal)
      val keys = Array[Byte](3, 26, 28)
      terminal.processInputBytes(keys)
      // Bounded reads: a key swallowed as a signal yields -2 instead of blocking.
      assert(keys.map(_ => terminal.reader().read(1000L)).toList == List(3, 26, 28))
    finally terminal.close()

  test("a resize signal reaches every listener until it unregisters"):
    val terminal = new LineDisciplineTerminal("test", "ansi", new ByteArrayOutputStream(), StandardCharsets.UTF_8)
    try
      var calls  = List.empty[String]
      val signal = new JLineTerminalBackend.ResizeSignal(terminal)
      val first  = signal.listen(() => calls ::= "first")
      signal.listen(() => throw new RuntimeException("boom")): Unit
      signal.listen(() => calls ::= "last"): Unit
      terminal.raise(Terminal.Signal.WINCH)
      assert(calls == List("last", "first"))
      first()
      terminal.raise(Terminal.Signal.WINCH)
      assert(calls == List("last", "last", "first"))
    finally terminal.close()

  test("default onResize returns None"):
    assert(makeBackend().onResize(() => ()).isEmpty)

  test("default capabilities is Capabilities.default"):
    val backend = new TerminalBackend:
      override def reader: Reader = new StringReader("")
      override def writer: Writer = new StringWriter()
      override def width: Int     = 1
      override def height: Int    = 1
      override def close(): Unit  = ()
    assert(backend.capabilities == Capabilities.default)

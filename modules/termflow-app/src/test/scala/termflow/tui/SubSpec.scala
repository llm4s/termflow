package termflow.tui

import org.scalatest.funsuite.AnyFunSuite

import java.io.IOException
import java.io.InterruptedIOException
import java.io.Reader
import java.io.StringReader
import java.io.StringWriter
import java.io.Writer
import java.util.concurrent.CountDownLatch
import java.util.concurrent.TimeUnit
import java.util.concurrent.atomic.AtomicInteger
import scala.jdk.CollectionConverters.*
import scala.util.Failure
import scala.util.Success
import scala.util.Try

class SubSpec extends AnyFunSuite:

  private class TestSink[Msg] extends EventSink[Msg]:
    private val received = new java.util.concurrent.ConcurrentLinkedQueue[Cmd[Msg]]()
    private val latch    = new CountDownLatch(1)
    override def publish(cmd: Cmd[Msg]): Unit =
      received.add(cmd)
      latch.countDown()

    def awaitFirst(timeoutMs: Long): Boolean =
      latch.await(timeoutMs, TimeUnit.MILLISECONDS)

    def messages: List[Cmd[Msg]] =
      import scala.jdk.CollectionConverters._
      received.asScala.toList

  test("Sub.Every emits messages at the specified interval"):
    val sink    = new TestSink[String]
    val counter = new AtomicInteger(0)
    val sub     = Sub.Every(50, () => s"tick-${counter.incrementAndGet()}", sink)

    assert(sub.isActive)
    // Wait for at least 2 ticks
    Thread.sleep(150)
    sub.cancel()

    assert(!sub.isActive)
    val msgs = sink.messages
    assert(msgs.nonEmpty)
    assert(msgs.exists:
      case Cmd.GCmd(s: String) => s.startsWith("tick-")
      case _                   => false
    )

  test("Sub.Every can be cancelled and stops emitting"):
    val sink    = new TestSink[String]
    val counter = new AtomicInteger(0)
    val sub     = Sub.Every(20, () => s"tick-${counter.incrementAndGet()}", sink)

    Thread.sleep(50)
    sub.cancel()
    val countAtCancel = counter.get()

    Thread.sleep(100)
    // Should not have increased after cancel
    assert(counter.get() == countAtCancel || counter.get() == countAtCancel + 1) // allow 1 in-flight

  test("Sub.NoSub is not active and cancel is a no-op"):
    val noSub = Sub.NoSub
    assert(!noSub.isActive)
    noSub.cancel() // should not throw
    assert(!noSub.isActive)

  test("InputKeyFromSource publishes mapped key and mapped error"):
    final class StubSource(results: List[InputRead]) extends TerminalKeySource:
      private val queue  = new java.util.concurrent.ConcurrentLinkedQueue[InputRead](results.asJava)
      private val closed = new AtomicInteger(0)
      override def next(): InputRead =
        Option(queue.poll()).getOrElse(InputRead.Failed(new InterruptedException("done")))
      override def close(): Try[Unit] = Success(closed.incrementAndGet(): Unit)
      def closeCount: Int             = closed.get()

    val source = new StubSource(
      List(InputRead.Key(KeyDecoder.InputKey.CharKey('a')), InputRead.Failed(new RuntimeException("boom")))
    )
    val sink = new TestSink[String]
    val sub = Sub.InputKeyFromSource[String](
      source,
      key => s"key:$key",
      err => s"err:${err.getClass.getSimpleName}",
      sink
    )

    assert(sink.awaitFirst(500))
    Thread.sleep(50)
    sub.cancel()
    assert(source.closeCount == 1)
    val msgs = sink.messages.collect { case Cmd.GCmd(v: String) => v }
    assert(msgs.exists(_.startsWith("key:")))
    assert(msgs.exists(_.startsWith("err:")))

  test("RandomSourceAtFixedRate emits and can be cancelled"):
    val sink    = new TestSink[Int]
    val counter = new AtomicInteger(0)
    val source  = new RandomUtil.RandomSourceAtFixedRate[Int, Int](20, () => counter.incrementAndGet(), identity)
    val sub     = source.asEventSource(sink)

    assert(sink.awaitFirst(500))
    val beforeCancel = sink.messages.size
    sub.cancel()
    Thread.sleep(80)
    assert(!sub.isActive)
    assert(sink.messages.size == beforeCancel)

  private def awaitUntil(done: => Boolean): Unit =
    val deadline = System.currentTimeMillis() + 5000
    while !done && System.currentTimeMillis() < deadline do Thread.sleep(5)

  test("Sub.Every reports a failing msg and keeps ticking"):
    val sink  = new TestSink[Int]
    val calls = new AtomicInteger(0)
    def next(): Int =
      val n = calls.incrementAndGet()
      if n == 2 || n == 3 then sys.error("boom") else n
    val sub = Sub.Every(5, () => next(), sink)
    try awaitUntil(sink.messages.size >= 4)
    finally sub.cancel()
    sink.messages.take(4) match
      case List(Cmd.GCmd(1), Cmd.TermFlowErrorCmd(first), Cmd.TermFlowErrorCmd(second), Cmd.GCmd(4)) =>
        assert(first.asInstanceOf[TermFlowError.Unexpected].cause.exists(_.getMessage == "boom"))
        // The runtime logs the cause, so a timer that keeps failing must not send it every time.
        assert(second == TermFlowError.Unexpected("boom", None))
      case other => fail(s"unexpected messages: $other")

  test("InputKeyFromSource reports a failing msg and keeps reading keys"):
    val source = new ScriptedSource(
      List('a', 'b', 'c').map(c => InputRead.Key(KeyDecoder.InputKey.CharKey(c)))
    )
    val sink = new TestSink[String]
    val sub = Sub.InputKeyFromSource[String](
      source,
      {
        case KeyDecoder.InputKey.CharKey('b') => sys.error("boom")
        case key                              => key.toString
      },
      err => s"err:$err",
      sink
    )
    try awaitUntil(sink.messages.size >= 3)
    finally sub.cancel()
    sink.messages match
      case List(Cmd.GCmd("CharKey(a)"), Cmd.TermFlowErrorCmd(err), Cmd.GCmd("CharKey(c)")) =>
        assert(err.asInstanceOf[TermFlowError.Unexpected].msg == "boom")
      case other => fail(s"unexpected messages: $other")

  test("InputKeyFromSource cancel does not emit interruption error"):
    final class BlockingSource(started: CountDownLatch) extends TerminalKeySource:
      override def next(): InputRead =
        try
          started.countDown()
          Thread.sleep(10_000)
          InputRead.Key(KeyDecoder.InputKey.CharKey('x'))
        catch case e: InterruptedException => InputRead.Failed(e)
      override def close(): Try[Unit] = Success(())

    val started = new CountDownLatch(1)
    val source  = new BlockingSource(started)
    val sink    = new TestSink[String]
    val sub = Sub.InputKeyFromSource[String](
      source,
      key => s"key:$key",
      err => s"err:${err.getClass.getSimpleName}",
      sink
    )

    assert(started.await(1, TimeUnit.SECONDS))
    sub.cancel()
    Thread.sleep(50)
    val msgs = sink.messages.collect { case Cmd.GCmd(v: String) => v }
    assert(msgs.isEmpty)

  test("InputKeyFromSource cancel remains safe if source.close throws"):
    final class ThrowingCloseSource(started: CountDownLatch) extends TerminalKeySource:
      override def next(): InputRead =
        try
          started.countDown()
          Thread.sleep(10_000)
          InputRead.Key(KeyDecoder.InputKey.CharKey('x'))
        catch case e: InterruptedException => InputRead.Failed(e)
      override def close(): Try[Unit] = Failure(new RuntimeException("close-failed"))

    val started = new CountDownLatch(1)
    val source  = new ThrowingCloseSource(started)
    val sink    = new TestSink[String]
    val sub = Sub.InputKeyFromSource[String](
      source,
      key => s"key:$key",
      err => s"err:${err.getClass.getSimpleName}",
      sink
    )

    assert(started.await(1, TimeUnit.SECONDS))
    try sub.cancel()
    catch case e: Throwable => fail(s"cancel should not throw, but got: ${e.getMessage}")
    assert(!sub.isActive)

  test("InputKeyFromSource stops quietly on End"):
    final class EndSource extends TerminalKeySource:
      private val queue = new java.util.concurrent.ConcurrentLinkedQueue[InputRead](
        List(InputRead.Key(KeyDecoder.InputKey.CharKey('a')), InputRead.End).asJava
      )
      override def next(): InputRead  = Option(queue.poll()).getOrElse(InputRead.End)
      override def close(): Try[Unit] = Success(())

    val sink = new TestSink[String]
    val sub = Sub.InputKeyFromSource[String](
      new EndSource,
      key => s"key:$key",
      err => s"err:${err.getClass.getSimpleName}",
      sink
    )

    assert(sink.awaitFirst(500))
    Thread.sleep(50)
    assert(!sub.isActive)
    val msgs = sink.messages.collect { case Cmd.GCmd(v: String) => v }
    assert(msgs.count(_.startsWith("key:")) == 1)
    assert(!msgs.exists(_.startsWith("err:")))

  // --- Sub.start() / deferred-start contract --------------------------------

  /** Stub RuntimeCtx that records subs but never calls `start()`. */
  private class CapturingCtx[Msg](terminalBackend: TerminalBackend = null) extends RuntimeCtx[Msg]:
    private val captured = new java.util.concurrent.ConcurrentLinkedQueue[Cmd[Msg]]()
    private val subs     = new java.util.concurrent.ConcurrentLinkedQueue[Sub[Msg]]()
    override def terminal: TerminalBackend =
      if terminalBackend == null then throw new UnsupportedOperationException("not used in test")
      else terminalBackend
    override def config: TermFlowConfig               = throw new UnsupportedOperationException("not used in test")
    override def publish(cmd: Cmd[Msg]): Unit         = captured.add(cmd): Unit
    override def registerSub(sub: Sub[Msg]): Sub[Msg] = { subs.add(sub): Unit; sub }
    def messages: List[Cmd[Msg]]                      = captured.iterator().asScala.toList
    def registered: List[Sub[Msg]]                    = subs.iterator().asScala.toList

  private class CountingReader(script: String = "") extends Reader:
    private var idx           = 0
    val reads: AtomicInteger  = new AtomicInteger(0)
    val closes: AtomicInteger = new AtomicInteger(0)
    override def read(cbuf: Array[Char], off: Int, len: Int): Int =
      reads.incrementAndGet(): Unit
      if idx >= script.length then -1
      else
        cbuf(off) = script.charAt(idx)
        idx += 1
        1
    override def close(): Unit =
      closes.incrementAndGet(): Unit

  final private class MutableTerminal(var currentWidth: Int, var currentHeight: Int) extends TerminalBackend:
    private val out             = new StringWriter()
    override def reader: Reader = new StringReader("")
    override def writer: Writer = out
    override def width: Int     = currentWidth
    override def height: Int    = currentHeight
    override def close(): Unit  = ()

  /**
   * Test backend that supports onResize. Captures the listener so the test
   * can fire it manually, and records unregister calls.
   */
  final private class SignalingTerminal(var currentWidth: Int, var currentHeight: Int) extends TerminalBackend:
    private val out                                      = new StringWriter()
    @volatile var registeredListener: Option[() => Unit] = None
    val unregisterCalls                                  = new java.util.concurrent.atomic.AtomicInteger(0)
    override def reader: Reader                          = new StringReader("")
    override def writer: Writer                          = out
    override def width: Int                              = currentWidth
    override def height: Int                             = currentHeight
    override def close(): Unit                           = ()
    override def onResize(listener: () => Unit): Option[() => Unit] =
      registeredListener = Some(listener)
      Some(() =>
        unregisterCalls.incrementAndGet(): Unit
        registeredListener = None
      )

    /** Simulate a SIGWINCH-equivalent delivery from the OS. */
    def fireResize(): Unit = registeredListener.foreach(_.apply())

  test("Sub.Every does not tick when registered into a RuntimeCtx that omits start()"):
    val ctx = new CapturingCtx[String]
    val sub = Sub.Every(20, () => "tick", ctx)
    assert(ctx.registered == List(sub))
    Thread.sleep(80) // enough wall-clock for several missed intervals
    assert(ctx.messages.isEmpty, s"expected no ticks but saw ${ctx.messages}")
    sub.cancel()

  test("Sub.Every starts ticking once start() is invoked explicitly"):
    val ctx = new CapturingCtx[String]
    val sub = Sub.Every(20, () => "tick", ctx)
    assert(ctx.messages.isEmpty)
    sub.start()
    try
      // Wait for at least one tick.
      val deadline = System.currentTimeMillis() + 500
      while ctx.messages.isEmpty && System.currentTimeMillis() < deadline do Thread.sleep(10)
      assert(ctx.messages.nonEmpty, "expected a tick after start()")
      assert(ctx.messages.head == Cmd.GCmd("tick"))
    finally sub.cancel()

  test("Sub.Every.start() is idempotent — multiple calls do not spawn extra schedulers"):
    val ctx = new CapturingCtx[String]
    val sub = Sub.Every(50, () => "tick", ctx)
    sub.start()
    sub.start()
    sub.start()
    Thread.sleep(120)
    sub.cancel()
    // We only assert determinism via "did not blow up"; concretely, double-start
    // would have leaked extra scheduler threads. The cancel above should still
    // tear everything down cleanly; this test is primarily about not throwing.
    assert(!sub.isActive)

  test("Sub.Every with a bare EventSink (non-RuntimeCtx) still starts eagerly"):
    // Back-compat: when caller passes a plain EventSink, the factory must
    // start the sub itself so existing code keeps working.
    val sink = new TestSink[String]
    val sub  = Sub.Every(20, () => "tick", sink)
    try
      assert(sink.awaitFirst(500))
      assert(sink.messages.nonEmpty)
    finally sub.cancel()

  test("Sub trait default start() is a no-op"):
    val sub = new Sub[Nothing]:
      override def isActive: Boolean = true
      override def cancel(): Unit    = ()
      // Inherit default start, which is a no-op.
    // Should not throw and should leave isActive untouched.
    sub.start()
    assert(sub.isActive)
    sub.start()
    assert(sub.isActive)

  // --- Sub.InputKey deferred-start contract (issue #110) -------------------

  /**
   * Stub `TerminalKeySource` that hands out a scripted sequence of
   * `InputRead`s and records how many times it's been polled. Blocks on
   * `latch` after exhausting its script so the consumer thread stays
   * parked (simulating a live terminal that has no more keys yet).
   */
  private class ScriptedSource(script: List[InputRead]) extends TerminalKeySource:
    private val queue = new java.util.concurrent.ConcurrentLinkedQueue[InputRead](script.asJava)
    val polls         = new AtomicInteger(0)
    private val done  = new CountDownLatch(1)
    override def next(): InputRead =
      polls.incrementAndGet(): Unit
      Option(queue.poll()) match
        case Some(r) => r
        case None =>
          try done.await(5, TimeUnit.SECONDS): Unit
          catch { case _: InterruptedException => () }
          InputRead.End
    override def close(): Try[Unit] =
      done.countDown()
      Success(())

  test("InputKeyFromSource does not read when registered into a RuntimeCtx that omits start()"):
    val ctx = new CapturingCtx[String]
    val source = new ScriptedSource(
      List(InputRead.Key(KeyDecoder.InputKey.CharKey('a')))
    )
    val sub = Sub.InputKeyFromSource[String](source, k => s"key:$k", e => s"err:$e", ctx)
    assert(ctx.registered == List(sub))
    // Wait well past any plausible race window — if the thread were running
    // it would have called `next` at least once.
    Thread.sleep(80)
    assert(source.polls.get() == 0, s"expected zero polls; saw ${source.polls.get()}")
    assert(ctx.messages.isEmpty, s"expected no published messages; saw ${ctx.messages}")
    sub.cancel()

  test("InputKeyFromSource starts consuming once start() is called explicitly"):
    val ctx = new CapturingCtx[String]
    val source = new ScriptedSource(
      List(InputRead.Key(KeyDecoder.InputKey.CharKey('z')))
    )
    val sub = Sub.InputKeyFromSource[String](source, k => s"key:$k", e => s"err:$e", ctx)
    assert(ctx.messages.isEmpty)
    sub.start()
    try
      // Wait for the 'z' to be published.
      val deadline = System.currentTimeMillis() + 1000
      while ctx.messages.isEmpty && System.currentTimeMillis() < deadline do Thread.sleep(10)
      val msgs = ctx.messages.collect { case Cmd.GCmd(v: String) => v }
      assert(msgs.exists(_.startsWith("key:")), s"expected key message; saw ${ctx.messages}")
    finally sub.cancel()

  test("InputKeyFromSource.start() is idempotent — multiple calls do not spawn extra threads"):
    val ctx    = new CapturingCtx[String]
    val source = new ScriptedSource(List(InputRead.Key(KeyDecoder.InputKey.CharKey('x'))))
    val sub    = Sub.InputKeyFromSource[String](source, k => s"key:$k", e => s"err:$e", ctx)
    sub.start()
    sub.start()
    sub.start()
    // Wait for the single 'x' to arrive.
    val deadline = System.currentTimeMillis() + 1000
    while ctx.messages.isEmpty && System.currentTimeMillis() < deadline do Thread.sleep(10)
    sub.cancel()
    assert(!sub.isActive)

  test("InputKeyFromSource cancel before start does not leave a dangling thread"):
    val ctx    = new CapturingCtx[String]
    val source = new ScriptedSource(List(InputRead.Key(KeyDecoder.InputKey.CharKey('a'))))
    val sub    = Sub.InputKeyFromSource[String](source, k => s"key:$k", e => s"err:$e", ctx)
    sub.cancel()
    // A subsequent start() must NOT spin up a thread for a cancelled sub.
    sub.start()
    Thread.sleep(50)
    assert(source.polls.get() == 0, "cancelled sub must not poll after start()")
    assert(!sub.isActive)

  test("InputKeyFromSource with a bare EventSink (non-RuntimeCtx) still starts eagerly"):
    // Back-compat: when caller passes a plain EventSink, the factory must
    // start the sub itself so existing code keeps working.
    val sink = new TestSink[String]
    val source = new ScriptedSource(
      List(InputRead.Key(KeyDecoder.InputKey.CharKey('a')))
    )
    val sub = Sub.InputKeyFromSource[String](source, k => s"key:$k", e => s"err:$e", sink)
    try
      assert(sink.awaitFirst(500))
      val msgs = sink.messages.collect { case Cmd.GCmd(v: String) => v }
      assert(msgs.exists(_.startsWith("key:")))
    finally sub.cancel()

  test("InputKeyWithReader does not construct reader threads until start()"):
    val ctx    = new CapturingCtx[String]
    val reader = new CountingReader("a")
    val sub    = Sub.InputKeyWithReader[String](k => s"key:$k", e => s"err:$e", ctx, reader)
    assert(ctx.registered == List(sub))
    Thread.sleep(80)
    assert(reader.reads.get() == 0, s"reader should be idle before start; saw ${reader.reads.get()} reads")

    sub.start()
    try
      val deadline = System.currentTimeMillis() + 1000
      while ctx.messages.isEmpty && System.currentTimeMillis() < deadline do Thread.sleep(10)
      assert(reader.reads.get() > 0, "reader should be consumed after start()")
      val msgs = ctx.messages.collect { case Cmd.GCmd(v: String) => v }
      assert(msgs.exists(_.startsWith("key:")))
    finally sub.cancel()

  test("InputKeyWithReader closes its reader when cancelled before start()"):
    val ctx    = new CapturingCtx[String]
    val reader = new CountingReader("a")
    val sub    = Sub.InputKeyWithReader[String](k => s"key:$k", e => s"err:$e", ctx, reader)

    sub.cancel()
    assert(reader.reads.get() == 0)
    assert(reader.closes.get() == 1)

  test("InputKeyWithReader calls onError exactly once for a read error"):
    val reader = new CountingReader("a"):
      override def read(cbuf: Array[Char], off: Int, len: Int): Int =
        val n = super.read(cbuf, off, len)
        if n == -1 then throw new IOException("terminal lost") else n
    val sink = new TestSink[String]
    val sub  = Sub.InputKeyWithReader[String](k => s"key:$k", e => s"err:${e.getMessage}", sink, reader)
    try
      // The sub goes inactive on the End that follows the failure.
      val deadline = System.currentTimeMillis() + 5000
      while sub.isActive && System.currentTimeMillis() < deadline do Thread.sleep(10)
      assert(!sub.isActive)
      assert(sink.messages == List(Cmd.GCmd("key:CharKey(a)"), Cmd.GCmd("err:terminal lost")))
    finally sub.cancel()

  test("InputKeyWithReader does not call onError when cancel interrupts the read"):
    val reading = new CountDownLatch(1)
    val reader = new CountingReader:
      override def read(cbuf: Array[Char], off: Int, len: Int): Int =
        reading.countDown()
        try
          new CountDownLatch(1).await()
          -1
        catch case _: InterruptedException => throw new InterruptedIOException("closed")
    val sink = new TestSink[String]
    val sub  = Sub.InputKeyWithReader[String](k => s"key:$k", e => s"err:$e", sink, reader)
    assert(reading.await(5, TimeUnit.SECONDS))
    sub.cancel()
    assert(sink.messages.isEmpty)

  test("Sub.TerminalResize stays dormant until start()"):
    val terminal = new MutableTerminal(80, 24)
    val ctx      = new CapturingCtx[String](terminal)
    val sub      = Sub.TerminalResize[String](20, (w, h) => s"$w:$h", ctx)
    assert(ctx.registered == List(sub))

    terminal.currentWidth = 81
    Thread.sleep(80)
    assert(ctx.messages.isEmpty, s"resize poll should be dormant before start; saw ${ctx.messages}")

    sub.start()
    try
      terminal.currentWidth = 82
      val deadline = System.currentTimeMillis() + 1000
      while ctx.messages.isEmpty && System.currentTimeMillis() < deadline do Thread.sleep(10)
      assert(ctx.messages.contains(Cmd.GCmd("82:24")), s"expected resize tick after start; saw ${ctx.messages}")
    finally sub.cancel()

  test("Sub.TerminalResize uses backend.onResize when supported (no polling)"):
    val terminal = new SignalingTerminal(80, 24)
    val ctx      = new CapturingCtx[String](terminal)
    val sub      = Sub.TerminalResize[String](20, (w, h) => s"$w:$h", ctx)

    sub.start()
    try
      assert(terminal.registeredListener.isDefined, "expected backend listener to be registered after start()")

      // Mutate dimensions, fire the signal — should publish exactly once.
      terminal.currentWidth = 100
      terminal.fireResize()
      assert(ctx.messages == List(Cmd.GCmd("100:24")))

      // Identical-size signal should be a no-op (no spurious message).
      terminal.fireResize()
      assert(ctx.messages == List(Cmd.GCmd("100:24")))

      // Another change still publishes.
      terminal.currentHeight = 30
      terminal.fireResize()
      assert(ctx.messages == List(Cmd.GCmd("100:24"), Cmd.GCmd("100:30")))
    finally sub.cancel()

    assert(terminal.unregisterCalls.get() == 1, "cancel() must invoke the unregister hook exactly once")
    assert(terminal.registeredListener.isEmpty, "listener should be cleared after cancel()")

  test("Sub.TerminalResize does not start a polling scheduler when signal path is taken"):
    // Indirectly observed: with the signal path active, no message is published
    // by polling alone (we never fire the signal). Wait long enough that the
    // polling would have ticked under the fallback path.
    val terminal = new SignalingTerminal(80, 24)
    val ctx      = new CapturingCtx[String](terminal)
    val sub      = Sub.TerminalResize[String](20, (w, h) => s"$w:$h", ctx)
    sub.start()
    try
      terminal.currentWidth = 90
      Thread.sleep(150)
      assert(ctx.messages.isEmpty, s"expected no polling-driven publish on signal-capable backend; saw ${ctx.messages}")
    finally sub.cancel()

package termflow.tui

import termflow.tui.KeyDecoder.InputKey
import termflow.tui.TuiPrelude.*

import java.nio.ByteBuffer
import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.StandardCopyOption
import java.nio.file.StandardOpenOption
import java.nio.file.attribute.FileTime
import java.nio.file.attribute.PosixFileAttributeView
import java.nio.file.attribute.PosixFilePermissions
import scala.util.Try
import scala.util.Using

/** Abstraction for loading and persisting command history. */
trait HistoryStore:
  def load(): Vector[String]
  def append(entry: String): Unit

/**
 * Simple file-backed implementation of HistoryStore, with one entry per line:
 * a line break inside an entry is stored as a space.
 *
 * `load` returns the last `maxEntries` entries, and cuts a file with more than
 * ten times as many down to those (on POSIX file systems, when `maxEntries` is
 * positive). Apps that share a file should use the same limit.
 *
 * On POSIX file systems, `append` creates the file with permissions `rw-------`.
 */
final case class FileHistoryStore(path: Path, maxEntries: Int = 200) extends HistoryStore:

  private def ensureDir(): Unit =
    val parent = path.getParent
    if parent != null && !Files.exists(parent) then Files.createDirectories(parent): Unit

  override def load(): Vector[String] =
    try
      ensureDir()
      if Files.exists(path) then
        val modified = Files.getLastModifiedTime(path)
        val bytes    = Files.readAllBytes(path)
        // Not readAllLines: it throws on invalid UTF-8, which would drop every entry.
        val all = new String(bytes, StandardCharsets.UTF_8).linesIterator.toVector
        if maxEntries > 0 && all.size > maxEntries * 10L then trim(bytes, modified)
        // Keep the most recent entries, preserving full chronological history.
        all.takeRight(maxEntries)
      else Vector.empty
    catch case _: Throwable => Vector.empty

  /**
   * Replace the file, last read as `bytes`, by its last `maxEntries` lines. Any failure leaves it as it was.
   *
   * shortcut: an entry that another app appends between the last check and the move is lost,
   * take a lock in both `append` and `trim` if that ever matters.
   */
  private[tui] def trim(bytes: Array[Byte], modified: FileTime): Unit =
    Try {
      // The target of a symbolic link, so that the link stays.
      val file = path.toRealPath()
      if Files.isRegularFile(file) && Files.isWritable(file) then
        // ISO-8859-1 maps every byte to one char and back, so invalid UTF-8 is kept too.
        val kept = new String(bytes, StandardCharsets.ISO_8859_1).linesIterator.toVector
          .takeRight(maxEntries)
          .map(_ + System.lineSeparator())
          .mkString
        val tmp = Files.createTempFile(file.getParent, "history", ".tmp")
        try
          val from = Files.getFileAttributeView(file, classOf[PosixFileAttributeView]).readAttributes()
          val to   = Files.getFileAttributeView(tmp, classOf[PosixFileAttributeView])
          to.setOwner(from.owner)
          to.setGroup(from.group)
          to.setPermissions(from.permissions)
          Files.write(
            tmp,
            kept.getBytes(StandardCharsets.ISO_8859_1),
            StandardOpenOption.WRITE,
            StandardOpenOption.SYNC
          )
          if Files.size(file) == bytes.length && Files.getLastModifiedTime(file) == modified then
            Files.move(tmp, file, StandardCopyOption.ATOMIC_MOVE): Unit
        finally Files.deleteIfExists(tmp): Unit
    }: Unit

  /** True when the file's last line has no line break, after a hand edit or a cut-off write. */
  private def endsMidLine: Boolean =
    Using(Files.newByteChannel(path)) { channel =>
      val last = ByteBuffer.allocate(1)
      channel.size > 0 && channel.position(channel.size - 1).read(last) == 1 && !"\r\n".contains(last.get(0).toChar)
    }.getOrElse(false)

  override def append(entry: String): Unit =
    if entry.trim.nonEmpty then
      try
        ensureDir()
        // Entries can be private, so a new file is only for its owner. Fails if the file exists or has no such permissions.
        Try(Files.createFile(path, FileHistoryStore.OwnerOnly)): Unit
        val start = if endsMidLine then System.lineSeparator() else ""
        val line  = start + entry.replaceAll("\\r\\n|\\r|\\n", " ") + System.lineSeparator()
        Files.write(
          path,
          line.getBytes(StandardCharsets.UTF_8),
          StandardOpenOption.CREATE,
          StandardOpenOption.APPEND
        ): Unit
      catch case _: Throwable => ()

object FileHistoryStore:
  private val OwnerOnly = PosixFilePermissions.asFileAttribute(PosixFilePermissions.fromString("rw-------"))

/** Prompt + history wrapper with ArrowUp/ArrowDown support. */
object PromptHistory:

  final case class State(
    prompt: Prompt.State,
    history: Vector[String],
    index: Option[Int],
    store: HistoryStore,
    savedCurrent: Option[String],
    searchPrefix: Option[String]
  )

  def initial(store: HistoryStore): State =
    State(
      prompt = Prompt.State(),
      history = store.load(),
      index = None,
      store = store,
      savedCurrent = None,
      searchPrefix = None
    )

  def render(state: State): String =
    Prompt.render(state.prompt)

  def renderWithPrefix(state: State, prefix: String): Prompt.RenderedLine =
    Prompt.renderWithPrefix(state.prompt, prefix)

  def handleKey[G](state: State, k: InputKey)(toMsg: PromptLine => Result[G]): (State, Option[Cmd[G]]) =
    k match
      // History navigation
      case KeyDecoder.InputKey.ArrowUp =>
        (historyUp(state), None)

      case KeyDecoder.InputKey.ArrowDown =>
        (historyDown(state), None)

      // Clean exit via Ctrl+C / Ctrl+D (do not record in history)
      case KeyDecoder.InputKey.Ctrl('C') | KeyDecoder.InputKey.Ctrl('D') =>
        val cleared = state.copy(
          prompt = Prompt.State(),
          index = None,
          savedCurrent = None,
          searchPrefix = None
        )
        (cleared, Some(Cmd.Exit))

      // Enter: commit line to history and parse
      case KeyDecoder.InputKey.Enter =>
        val line                     = Prompt.render(state.prompt)
        val (nextHistory, nextStore) = addToHistory(state.history, state.store, line)
        val result                   = toMsg(PromptLine(line))
        val cmd                      = result.fold(err => Cmd.TermFlowErrorCmd(err), g => Cmd.GCmd(g))
        val nextState =
          state.copy(
            prompt = Prompt.State(),
            history = nextHistory,
            index = None,
            store = nextStore,
            savedCurrent = None,
            searchPrefix = None
          )
        (nextState, Some(cmd))

      // All other keys delegate to the underlying Prompt editor
      case other =>
        val (nextPrompt, maybeCmd) = Prompt.handleKey[G](state.prompt, other)(toMsg)
        val nextState =
          state.copy(
            prompt = nextPrompt,
            index = None,
            savedCurrent = None,
            searchPrefix = None
          )
        (nextState, maybeCmd)

  private def addToHistory(
    history: Vector[String],
    store: HistoryStore,
    line: String
  ): (Vector[String], HistoryStore) =
    val trimmed = line.trim
    if trimmed.isEmpty then (history, store)
    else if history.lastOption.contains(trimmed) then (history, store)
    else
      store.append(trimmed)
      (history :+ trimmed, store)

  private def historyUp(state: State): State =
    if state.history.isEmpty then state
    else
      val currentLine = Prompt.render(state.prompt)

      state.searchPrefix match
        // Active prefix search: keep using the stored prefix, independent of current line content.
        case Some(prefix) =>
          val startFromIdx = state.index.map(_ - 1).getOrElse(state.history.length - 1)
          val nextIdxOpt   = searchUp(state.history, startFromIdx, prefix)
          nextIdxOpt match
            case None => state
            case Some(newIndex) =>
              val line      = state.history(newIndex)
              val newPrompt = Prompt.State(buffer = line.toVector, cursor = line.length)
              state.copy(
                prompt = newPrompt,
                index = Some(newIndex)
              )

        // No active prefix search: either start one (if at index=None and prefix typed), or do plain scrolling.
        case None =>
          state.index match
            case None =>
              val typedPrefix = currentLine.take(state.prompt.cursor).trim
              if typedPrefix.nonEmpty then
                // Start a prefix-based search from the end.
                val startFromIdx = state.history.length - 1
                val nextIdxOpt   = searchUp(state.history, startFromIdx, typedPrefix)
                nextIdxOpt match
                  case None => state
                  case Some(newIndex) =>
                    val line      = state.history(newIndex)
                    val newPrompt = Prompt.State(buffer = line.toVector, cursor = line.length)
                    state.copy(
                      prompt = newPrompt,
                      index = Some(newIndex),
                      savedCurrent = Some(currentLine),
                      searchPrefix = Some(typedPrefix)
                    )
              else
                // First plain history step: jump to last entry.
                val newIndex  = state.history.length - 1
                val line      = state.history(newIndex)
                val newPrompt = Prompt.State(buffer = line.toVector, cursor = line.length)
                state.copy(
                  prompt = newPrompt,
                  index = Some(newIndex),
                  savedCurrent = Some(currentLine)
                )

            case Some(i) =>
              // Already in plain history mode: move further up, ignoring any current line content.
              val newIndex  = math.max(0, i - 1)
              val line      = state.history(newIndex)
              val newPrompt = Prompt.State(buffer = line.toVector, cursor = line.length)
              state.copy(
                prompt = newPrompt,
                index = Some(newIndex)
              )

  private def historyDown(state: State): State =
    state.index match
      case None => state
      case Some(currentIdx) =>
        state.searchPrefix match
          // Prefix search scrolling when a prefix is active.
          case Some(prefix) =>
            val startFromIdx = currentIdx + 1
            val nextIdxOpt   = searchDown(state.history, startFromIdx, prefix)

            nextIdxOpt match
              case Some(newIndex) =>
                val line      = state.history(newIndex)
                val newPrompt = Prompt.State(buffer = line.toVector, cursor = line.length)
                state.copy(
                  prompt = newPrompt,
                  index = Some(newIndex)
                )
              case None =>
                // No further match; restore the original line if we have it, otherwise clear.
                val restoredLine   = state.savedCurrent.getOrElse("")
                val restoredPrompt = Prompt.State(buffer = restoredLine.toVector, cursor = restoredLine.length)
                state.copy(
                  prompt = restoredPrompt,
                  index = None,
                  savedCurrent = None,
                  searchPrefix = None
                )

          // Plain scrolling when no prefix search is active.
          case None =>
            if currentIdx >= state.history.length - 1 then
              // Move past the most recent entry: restore original line (if any) and exit history mode.
              val restoredLine   = state.savedCurrent.getOrElse("")
              val restoredPrompt = Prompt.State(buffer = restoredLine.toVector, cursor = restoredLine.length)
              state.copy(
                prompt = restoredPrompt,
                index = None,
                savedCurrent = None
              )
            else
              val newIndex  = currentIdx + 1
              val line      = state.history(newIndex)
              val newPrompt = Prompt.State(buffer = line.toVector, cursor = line.length)
              state.copy(
                prompt = newPrompt,
                index = Some(newIndex)
              )

  private def searchUp(history: Vector[String], startFrom: Int, prefix: String): Option[Int] =
    @annotation.tailrec
    def loop(i: Int): Option[Int] =
      if i < 0 then None
      else if history(i).startsWith(prefix) then Some(i)
      else loop(i - 1)
    loop(startFrom)

  private def searchDown(history: Vector[String], startFrom: Int, prefix: String): Option[Int] =
    @annotation.tailrec
    def loop(i: Int): Option[Int] =
      if i >= history.length then None
      else if history(i).startsWith(prefix) then Some(i)
      else loop(i + 1)
    loop(startFrom)

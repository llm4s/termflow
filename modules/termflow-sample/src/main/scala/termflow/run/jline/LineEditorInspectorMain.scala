package termflow.run.jline

import termflow.tui.ConsoleKeyPressSource
import termflow.tui.InputRead
import termflow.tui.JLineTerminalBackend
import termflow.tui.KeyDecoder
import termflow.tui.Prompt

object LineEditorInspectorMain:
  def main(args: Array[String]): Unit =
    val backend = new JLineTerminalBackend()
    val source  = ConsoleKeyPressSource(backend.reader)
    var state   = Prompt.State()
    var running = true

    def clearScreen(): Unit =
      // Clear screen and move cursor to home without using the alt buffer
      print("\u001b[2J")
      print("\u001b[H")

    def moveTo(x: Int, y: Int): Unit =
      print(s"\u001b[${y};${x}H")

    val prefix = "[]> "

    while running do
      source.next() match
        case InputRead.Failed(e) =>
          clearScreen()
          moveTo(1, 1)
          println("LineEditor Inspector – error reading key")
          println(s"Error: ${e.getMessage}")
          println("Press Escape or Ctrl+C to exit.")

        case InputRead.End =>
          running = false

        case InputRead.Key(key) =>
          key match
            case KeyDecoder.InputKey.Escape | KeyDecoder.InputKey.Ctrl('C') =>
              running = false

            case other =>
              // Feed key into the prompt state; ignore produced commands
              val (nextState, _) =
                Prompt.handleKey[Unit](state, other)(_ => Right(()))
              state = nextState

              val text   = Prompt.render(state)
              val cursor = math.max(0, math.min(state.cursor, text.length))

              clearScreen()

              // Render input line with inline visual cursor (underlined character)
              moveTo(1, 1)
              print("\u001b[2K")
              print(prefix)

              val (left, right) = text.splitAt(cursor)
              print(left)
              if right.nonEmpty then
                val ch   = right.head
                val tail = right.tail
                // Highlight the character at the cursor with reverse video
                print("\u001b[7m")
                print(ch)
                print("\u001b[0m")
                print(tail)
              else
                // Cursor at end: show a highlighted space
                print("\u001b[7m \u001b[0m")

              // Debug info below
              moveTo(1, 3)
              print(s"TEXT   : '$text'")
              moveTo(1, 4)
              print(s"CURSOR : $cursor")
              moveTo(1, 5)
              print(s"LAST   : $other")

    backend.close()
    clearScreen()
    println("Exiting LineEditor Inspector.")

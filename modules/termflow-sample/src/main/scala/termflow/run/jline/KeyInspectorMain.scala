package termflow.run.jline

import termflow.tui.ConsoleKeyPressSource
import termflow.tui.InputRead
import termflow.tui.JLineTerminalBackend
import termflow.tui.KeyDecoder

object KeyInspectorMain:
  def main(args: Array[String]): Unit =
    val backend = new JLineTerminalBackend()
    val source  = ConsoleKeyPressSource(backend.reader)
    var running = true
    var history = List.empty[String]

    def clearScreen(): Unit =
      // Clear screen and move cursor to home without using the alt buffer
      print("\u001b[2J")
      print("\u001b[H")

    while running do
      source.next() match
        case InputRead.Failed(e) =>
          history = s"ERROR: ${e.getMessage}" :: history
        case InputRead.End =>
          running = false
        case InputRead.Key(key) =>
          val line = key.toString
          history = line :: history.take(20)
          key match
            case KeyDecoder.InputKey.Escape | KeyDecoder.InputKey.Ctrl('C') =>
              running = false
            case _ =>
              ()

      clearScreen()
      println("KeyInspector – press keys to see decoded InputKey")
      println("Press Escape or Ctrl+C to exit.")
      println()
      println("Last key:")
      history.headOption.foreach(k => println(s"  $k"))
      println()
      println("Recent keys:")
      history.foreach(k => println(s"  $k"))

    backend.close()
    println("Exiting KeyInspector.")

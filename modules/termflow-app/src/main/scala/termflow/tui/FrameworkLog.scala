package termflow.tui

import java.io.PrintWriter
import java.io.StringWriter
import java.time.Instant
import scala.util.Try

final private[tui] class FrameworkLog private (logPath: LogPath):
  private def append(level: String, message: => String): Try[Unit] =
    Try(s"${Instant.now()} [$level] $message").flatMap(logPath.appendUtf8Line(_))

  def info(message: => String): Try[Unit] =
    append("INFO", message)

  def warn(message: => String): Try[Unit] =
    append("WARN", message)

  def error(message: => String): Try[Unit] =
    append("ERROR", message)

  /** Log `cause` with its full stack trace, including nested causes. */
  def error(cause: Throwable): Try[Unit] =
    error {
      val trace = new StringWriter()
      cause.printStackTrace(new PrintWriter(trace, true))
      trace.toString.stripLineEnd
    }

private[tui] object FrameworkLog:
  def apply(config: LoggingConfig): FrameworkLog =
    new FrameworkLog(config.path)

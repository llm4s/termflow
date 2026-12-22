package termflow.tui

import pureconfig.ConfigReader
import pureconfig.ConfigSource

import java.nio.charset.StandardCharsets
import java.nio.file.Files
import java.nio.file.LinkOption
import java.nio.file.Path
import java.nio.file.StandardCopyOption
import java.nio.file.StandardOpenOption
import java.nio.file.attribute.PosixFilePermissions
import scala.util.Try

opaque type LogPath = Path

object LogPath:
  def apply(path: Path): LogPath =
    path

  extension (logPath: LogPath)
    def path: Path =
      logPath

    def appendUtf8Line(line: String): Try[Unit] =
      Try:
        parentOption.foreach(Files.createDirectories(_): Unit)
        Files.write(
          logPath,
          (line + System.lineSeparator()).getBytes(StandardCharsets.UTF_8),
          StandardOpenOption.CREATE,
          StandardOpenOption.APPEND
        ): Unit

    /**
     * Move a file larger than `maxBytes` to `<name>.1`, replacing the earlier one, and start an empty file with the
     * same permissions. Leaves anything but a plain file alone: a device, a pipe or a symbolic link (`/dev/stderr`
     * is one).
     */
    private[tui] def rotateAbove(maxBytes: Long): Try[Unit] =
      Try:
        if Files.isRegularFile(logPath, LinkOption.NOFOLLOW_LINKS) && Files.size(logPath) > maxBytes then
          val permissions = Try(Files.getPosixFilePermissions(logPath))
          Files.move(logPath, logPath.resolveSibling(s"${logPath.getFileName}.1"), StandardCopyOption.REPLACE_EXISTING)
          permissions.foreach(p => Files.createFile(logPath, PosixFilePermissions.asFileAttribute(p)))

    private def parentOption: Option[Path] =
      Option(logPath.getParent)

final case class TermFlowConfig(
  logging: LoggingConfig,
  metrics: MetricsConfig,
  accessibility: AccessibilityConfig = AccessibilityConfig(reducedMotion = false),
  mouse: MouseConfig = MouseConfig(enabled = true)
)

object TermFlowConfig:
  def load(): Try[TermFlowConfig] =
    TermFlowConfigLoader.load()

final case class LoggingConfig(path: LogPath)

final case class MetricsConfig(enabled: Boolean)

/**
 * Accessibility-related runtime preferences.
 *
 * @param reducedMotion When `true`, cosmetic animation (spinners, pulse
 *                      effects, indeterminate-style progress) should be
 *                      suppressed in favour of static rendering. Resolved
 *                      from the `TERMFLOW_REDUCED_MOTION` env var; default
 *                      `false`.
 */
final case class AccessibilityConfig(reducedMotion: Boolean)

/**
 * Mouse input.
 *
 * @param enabled When `true`, a terminal that supports it sends clicks, drags
 *                and the wheel to the app as `InputKey.Mouse`. When `false` the
 *                terminal keeps the mouse, so the user can select text with a
 *                plain drag. Overridden by the `TERMFLOW_MOUSE` env var;
 *                default `true`.
 */
final case class MouseConfig(enabled: Boolean)

private[tui] object TermFlowConfigLoader:
  final private case class RawTermFlowConfig(
    logging: RawLoggingConfig,
    metrics: RawMetricsConfig,
    accessibility: Option[RawAccessibilityConfig] = None,
    mouse: Option[RawMouseConfig] = None
  ) derives ConfigReader

  final private case class RawLoggingConfig(path: Path) derives ConfigReader

  final private case class RawMetricsConfig(
    enabled: Boolean,
    envOverride: Option[String] = None
  ) derives ConfigReader

  final private case class RawAccessibilityConfig(
    reducedMotion: Boolean = false,
    envOverride: Option[String] = None
  ) derives ConfigReader

  final private case class RawMouseConfig(
    enabled: Boolean,
    envOverride: Option[String] = None
  ) derives ConfigReader

  def load(): Try[TermFlowConfig] =
    loadFrom(ConfigSource.default.at("termflow"))

  private[tui] def loadFrom(source: ConfigSource): Try[TermFlowConfig] =
    source
      .load[RawTermFlowConfig]
      .fold(
        failures => scala.util.Failure(IllegalStateException(failures.prettyPrint())),
        raw =>
          val a11y  = raw.accessibility.getOrElse(RawAccessibilityConfig())
          val mouse = raw.mouse.getOrElse(RawMouseConfig(enabled = true))
          scala.util.Success(
            TermFlowConfig(
              logging = LoggingConfig(path = LogPath(raw.logging.path)),
              metrics = MetricsConfig(enabled = resolveBool(raw.metrics.envOverride, raw.metrics.enabled)),
              accessibility = AccessibilityConfig(
                reducedMotion = resolveBool(a11y.envOverride, a11y.reducedMotion)
              ),
              mouse = MouseConfig(enabled = resolveBool(mouse.envOverride, mouse.enabled))
            )
          )
      )

  private def resolveBool(envOverride: Option[String], default: Boolean): Boolean =
    envOverride.map(parseBoolean).getOrElse(default)

  private def parseBoolean(value: String): Boolean =
    value.nonEmpty && value != "0" && !value.equalsIgnoreCase("false")

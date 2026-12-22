package termflow.tui

import org.scalatest.funsuite.AnyFunSuite

import java.nio.file.Files
import java.nio.file.Path
import java.nio.file.attribute.PosixFilePermissions

class FrameworkLogSpec extends AnyFunSuite:

  private def withLog[A](f: (FrameworkLog, java.nio.file.Path) => A): A =
    val tmp = Files.createTempFile("framework-log", ".log")
    f(FrameworkLog(LoggingConfig(LogPath(tmp))), tmp)

  test("info / warn / error all append a line tagged with the level"):
    withLog { (log, path) =>
      assert(log.info("hello-info").isSuccess)
      assert(log.warn("hello-warn").isSuccess)
      assert(log.error("hello-error").isSuccess)
      val text = Files.readString(path)
      assert(text.contains("[INFO] hello-info"))
      assert(text.contains("[WARN] hello-warn"))
      assert(text.contains("[ERROR] hello-error"))
    }

  test("LogPath.appendUtf8Line creates the parent directory if missing"):
    val tmpDir = Files.createTempDirectory("framework-log-parent")
    val nested = tmpDir.resolve("a/b/c.log")
    val log    = FrameworkLog(LoggingConfig(LogPath(nested)))
    assert(log.info("nested").isSuccess)
    assert(Files.exists(nested))
    val text = Files.readString(nested)
    assert(text.contains("[INFO] nested"))

  private def withBigLog[A](f: (Path, Path) => A): A =
    val path = Files.createTempDirectory("framework-log-big").resolve("termflow.log")
    Files.writeString(path, "old\n")
    val file = new java.io.RandomAccessFile(path.toFile, "rw")
    try file.setLength(5L * 1024 * 1024 + 1)
    finally file.close()
    f(path, path.resolveSibling("termflow.log.1"))

  test("a log above 5 MB is moved to <name>.1 at start-up, replacing the earlier one"):
    withBigLog { (path, rotated) =>
      val perms = PosixFilePermissions.fromString("rw-------")
      Files.setPosixFilePermissions(path, perms)
      Files.writeString(rotated, "older")
      assert(FrameworkLog(LoggingConfig(LogPath(path))).info("new").isSuccess)
      assert(Files.size(rotated) > 5L * 1024 * 1024)
      assert(Files.readString(path).linesIterator.toList.map(_.takeRight(10)) == List("[INFO] new"))
      assert(Files.getPosixFilePermissions(path) == perms)
      // The new log is small, so the next start leaves both files alone.
      FrameworkLog(LoggingConfig(LogPath(path)))
      assert(Files.size(rotated) > 5L * 1024 * 1024)
    }

  test("a big log that cannot be moved is still written to"):
    withBigLog { (path, rotated) =>
      Files.createDirectories(rotated.resolve("in-the-way"))
      assert(FrameworkLog(LoggingConfig(LogPath(path))).info("new").isSuccess)
      assert(Files.size(path) > 5L * 1024 * 1024)
    }

  test("a log path that is not a plain file is never moved"):
    withBigLog { (path, _) =>
      val link = Files.createSymbolicLink(path.resolveSibling("link"), path)
      FrameworkLog(LoggingConfig(LogPath(link)))
      assert(Files.isSymbolicLink(link))
      assert(path.getParent.toFile.list().toSet == Set("termflow.log", "link"))
    }

  test("LogPath.path round-trips back to the underlying Path"):
    val tmp = Files.createTempFile("logpath", ".log")
    val lp  = LogPath(tmp)
    assert(lp.path == tmp)

package quintconnect4s

import java.io.IOException
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}

/** munit's `intercept` only catches non-fatal throwables, so interruption cases catch by hand. */
class TempDirSuite extends munit.FunSuite:

  /** Injected cleanup that removes the directory first, so a failing test leaves nothing behind. */
  private def failingCleanup(failure: IOException)(path: Path): Unit =
    Files.delete(path)
    throw failure

  test("propagates an interruption from the body") {
    val interrupted = new InterruptedException("stop")
    val thrown =
      try
        TempDir.using("quintconnect4s-test-") { _ => throw interrupted }
        fail("expected an interruption")
      catch case error: InterruptedException => error

    assert(thrown eq interrupted, "the original interruption must escape unchanged")
    assertEquals(thrown.getSuppressed.toList, Nil)
  }

  test("suppresses a cleanup failure on the interruption") {
    val interrupted = new InterruptedException("stop")
    val cleanup     = new IOException("delete failed")
    val thrown =
      try
        TempDir.usingWith("quintconnect4s-test-", failingCleanup(cleanup)) { _ => throw interrupted }
        fail("expected an interruption")
      catch case error: InterruptedException => error

    assert(thrown eq interrupted, "the original interruption must escape unchanged")
    assertEquals(thrown.getSuppressed.toList.length, 1)
    assert(thrown.getSuppressed.head eq cleanup, "the cleanup failure must be the suppressed one")
  }

  test("reports a cleanup failure when the body succeeded") {
    val cleanup = new IOException("delete failed")
    var dir: Path = null
    val error = intercept[MbtFailure] {
      TempDir.usingWith("quintconnect4s-test-", path => { dir = path; failingCleanup(cleanup)(path) }) { _ => () }
    }

    assert(clue(error.getMessage).contains(dir.toString), "the message names the directory")
    assert(error.getCause eq cleanup, "the cleanup failure is the cause")
  }

  test("removes the temporary directory") {
    var dir: Path = null
    TempDir.using("quintconnect4s-test-") { path =>
      dir = path
      Files.writeString(path.resolve("keep.txt"), "x", StandardCharsets.UTF_8)
    }

    assert(dir != null)
    assert(!Files.exists(dir), s"$dir should have been removed")
  }

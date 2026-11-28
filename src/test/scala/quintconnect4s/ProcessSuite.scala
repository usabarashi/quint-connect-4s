package quintconnect4s

import java.nio.file.Paths
import scala.concurrent.duration.*

class ProcessSuite extends munit.FunSuite:

  private val cwd = Paths.get(".")

  test("captures the merged output and the exit code") {
    val result = Process.run(List("/bin/sh", "-c", "echo out; echo err >&2; exit 3"), cwd, 30.seconds)
    assertEquals(result.exitCode, 3)
    assert(clue(result.output).contains("out"))
    assert(clue(result.output).contains("err"))
  }

  test("drains large output without deadlocking") {
    val script = "i=0; while [ $i -lt 20000 ]; do echo line; i=$((i+1)); done"
    val result = Process.run(List("/bin/sh", "-c", script), cwd, 60.seconds)
    assertEquals(result.exitCode, 0)
    assertEquals(result.output.linesIterator.size, 20000)
  }

  test("kills a process that keeps its output open") {
    val error = intercept[MbtFailure] {
      Process.run(List("/bin/sh", "-c", "echo started; exec sleep 30"), cwd, 1.second)
    }
    assert(clue(error.getMessage).contains("did not finish within"))
  }

  test("reads output that reaches EOF") {
    val in = new java.io.ByteArrayInputStream("hello".getBytes(java.nio.charset.StandardCharsets.UTF_8))
    assertEquals(new OutputCapture("fake", in, 5.seconds).result(), "hello")
  }

  test("reports output that never reaches EOF and stops the reader") {
    val in     = new java.io.PipedInputStream()
    val writer = new java.io.PipedOutputStream(in)
    writer.write("started".getBytes(java.nio.charset.StandardCharsets.UTF_8))
    val capture = new OutputCapture("fake", in, 200.millis)
    try
      val error = intercept[MbtFailure](capture.result())
      assert(clue(error.getMessage).contains("did not reach EOF within 200 ms"))
      assert(!clue(capture.isRunning), "the reader must be cancelled before the writer is closed")
    finally writer.close()
  }

  test("cancels a capture on demand") {
    val in     = new java.io.PipedInputStream()
    val writer = new java.io.PipedOutputStream(in)
    val capture = new OutputCapture("fake", in, 5.seconds)
    assert(capture.isRunning)
    capture.cancel()
    assert(!capture.isRunning)
    writer.close()
  }

  test("cancel does not wait for a blocking close") {
    val release     = new java.util.concurrent.CountDownLatch(1)
    val closeCalled = new java.util.concurrent.CountDownLatch(1)
    val input = new java.io.InputStream:
      def read(): Int = -1
      override def close(): Unit =
        closeCalled.countDown()
        release.await()

    val capture = new OutputCapture("fake", input, 50.millis)

    // cancel() runs on a worker so that a regression to synchronous close() fails fast instead of
    // hanging this test before its assertions and cleanup can run.
    val cancelDone = new java.util.concurrent.CountDownLatch(1)
    val worker = new Thread(() =>
      try capture.cancel()
      finally cancelDone.countDown()
    )
    worker.setDaemon(true)
    worker.start()

    try
      assert(closeCalled.await(2, java.util.concurrent.TimeUnit.SECONDS), "close was attempted")
      assert(cancelDone.await(2, java.util.concurrent.TimeUnit.SECONDS), "cancel must not wait for close")
    finally
      release.countDown()
      worker.join(2000)
  }

  test("requires a positive capture deadline") {
    val error = intercept[IllegalArgumentException] {
      new OutputCapture("fake", new java.io.ByteArrayInputStream(Array.emptyByteArray), Duration.Zero)
    }
    assert(clue(error.getMessage).contains("deadline must be positive"))
  }

  test("reports a stream that cannot be read") {
    val broken = new java.io.InputStream:
      def read(): Int = throw new java.io.IOException("boom")
    val error = intercept[MbtFailure](new OutputCapture("fake", broken, 5.seconds).result())
    assert(clue(error.getMessage).contains("could not be read"))
  }

  test("reports a missing executable as unavailable") {
    assert(!Process.available(List("/nonexistent/quint")))
    assert(Process.available(List("/bin/echo")))
  }

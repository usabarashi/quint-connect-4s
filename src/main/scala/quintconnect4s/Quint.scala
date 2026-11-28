package quintconnect4s

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path}
import java.util.concurrent.TimeUnit
import scala.concurrent.duration.*
import scala.jdk.CollectionConverters.*
import scala.util.control.NonFatal

/** A Quint specification to generate traces from.
  *
  * [[QuintSpec.Run]] drives `quint run` (simulation mode), [[QuintSpec.Test]] drives `quint test`.
  */
sealed trait QuintSpec:
  def spec: String

  def traces: Int = QuintSpec.DefaultTraces

  def command(seed: String, outDir: Path, quint: List[String]): List[String]

object QuintSpec:
  val DefaultTraces: Int = 100

  final case class Run(
      spec: String,
      main: Option[String] = None,
      init: Option[String] = None,
      step: Option[String] = None,
      maxSamples: Option[Int] = None,
      maxSteps: Option[Int] = None,
      backend: Option[String] = None
  ) extends QuintSpec:
    override def traces: Int = maxSamples.getOrElse(DefaultTraces)

    def command(seed: String, outDir: Path, quint: List[String]): List[String] =
      val n = traces.toString
      quint ++ List(
        "run",
        spec,
        "--seed",
        seed,
        "--max-samples",
        n,
        "--n-traces",
        n,
        "--out-itf",
        outDir.resolve("run_{seq}.itf.json").toString,
        "--mbt",
        "--verbosity",
        "0"
      ) ++ option("--main", main)
        ++ option("--init", init)
        ++ option("--step", step)
        ++ option("--max-steps", maxSteps.map(_.toString))
        ++ option("--backend", backend)

  final case class Test(
      spec: String,
      test: String,
      main: Option[String] = None,
      maxSamples: Option[Int] = None,
      backend: Option[String] = None
  ) extends QuintSpec:
    override def traces: Int = maxSamples.getOrElse(DefaultTraces)

    def command(seed: String, outDir: Path, quint: List[String]): List[String] =
      quint ++ List(
        "test",
        spec,
        "--seed",
        seed,
        "--match",
        exactMatch(test),
        "--max-samples",
        traces.toString,
        "--out-itf",
        outDir.resolve("test_{seq}.itf.json").toString,
        "--verbosity",
        "0"
      ) ++ option("--main", main)
        ++ option("--backend", backend)

  private val RegexMeta = "\\^$.|?*+()[]{}"

  /** Quint matches tests with a regex, so an exact test name has to escape metacharacters. */
  private def exactMatch(name: String): String =
    val escaped = name.flatMap(c => if RegexMeta.contains(c) then s"\\$c" else c.toString)
    "^" + escaped + "$"

  private def option(flag: String, value: Option[String]): List[String] =
    value.toList.flatMap(value => List(flag, value))

private[quintconnect4s] object Seed:
  /** Quint's Rust evaluator parses `--seed` as an unsigned 64-bit integer. */
  private val MaxSeed = "18446744073709551615"

  def resolve(explicit: Option[String]): String =
    explicit
      .map(validate)
      .orElse(Option(System.getenv("QUINT_SEED")).map(_.trim).filter(_.nonEmpty).map(validate))
      .getOrElse(randomSeed)

  def randomSeed: String =
    (java.util.concurrent.ThreadLocalRandom.current().nextLong() >>> 1).toString

  private def validate(raw: String): String =
    if !raw.trim.matches("[0-9]+") then invalid(raw)
    val seed = raw.trim.dropWhile(_ == '0') match
      case ""    => "0"
      case other => other
    if seed.length < MaxSeed.length || (seed.length == MaxSeed.length && seed <= MaxSeed) then seed
    else invalid(raw)

  private def invalid(raw: String): Nothing =
    val preview = if raw.length <= 40 then raw else raw.take(37) + "..."
    throw new MbtFailure(s"Quint accepts only an unsigned 64-bit integer as a seed, got `$preview`")

private[quintconnect4s] object Process:
  final case class Result(exitCode: Int, output: String):
    def isSuccess: Boolean = exitCode == 0

  def run(command: List[String], cwd: Path, timeout: FiniteDuration): Result =
    val builder = new ProcessBuilder(command.asJava)
    builder.directory(cwd.toFile)
    builder.redirectErrorStream(true)
    val process = builder.start()
    // Start draining before waiting: a child that writes more than the pipe buffer would block.
    val capture = new OutputCapture(command.head, process.getInputStream, 2.seconds)

    try
      process.getOutputStream.close()
      if !process.waitFor(timeout.toMillis, TimeUnit.MILLISECONDS) then
        kill(process)
        capture.cancel()
        throw new MbtFailure(s"`${command.head}` did not finish within ${timeout.toSeconds} s")
      Result(process.exitValue(), capture.result())
    catch
      case interrupted: InterruptedException =>
        kill(process)
        capture.cancel()
        Thread.currentThread().interrupt()
        throw new MbtFailure(s"`${command.head}` was interrupted", interrupted)
      case error: java.io.IOException =>
        kill(process)
        capture.cancel()
        throw new MbtFailure(s"Failed to run `${command.head}`", error)

  /** Best-effort termination of the process and its backend children. */
  private def kill(process: Process): Unit =
    process.descendants().iterator().asScala.foreach(_.destroyForcibly())
    process.destroyForcibly()
    ()

  def available(command: List[String]): Boolean =
    var process: Process = null
    try
      val builder = new ProcessBuilder((command :+ "--version").asJava)
      builder.redirectOutput(ProcessBuilder.Redirect.DISCARD)
      builder.redirectError(ProcessBuilder.Redirect.DISCARD)
      process = builder.start()
      process.getOutputStream.close()
      if process.waitFor(30, TimeUnit.SECONDS) then process.exitValue() == 0
      else
        kill(process)
        false
    catch
      case _: java.io.IOException =>
        if process != null then kill(process)
        false
      case interrupted: InterruptedException =>
        if process != null then kill(process)
        Thread.currentThread().interrupt()
        throw new MbtFailure(s"Interrupted while probing `${command.mkString(" ")}`", interrupted)

/** Reads the output of a process that may keep its stream open after exiting. */
private[quintconnect4s] final class OutputCapture(name: String, in: java.io.InputStream, deadline: FiniteDuration):
  require(deadline.toMillis > 0, "the output capture deadline must be positive")

  private val bytes     = new java.io.ByteArrayOutputStream
  private val completed = new java.util.concurrent.atomic.AtomicBoolean(false)
  private val failure   = new java.util.concurrent.atomic.AtomicReference[Throwable]()

  private val drain = new Thread(() =>
    try
      in.transferTo(bytes)
      completed.set(true)
    catch case NonFatal(error) => failure.set(error)
  )
  drain.setDaemon(true)
  drain.setUncaughtExceptionHandler((_, error) => failure.compareAndSet(null, error))
  drain.start()

  def isRunning: Boolean = drain.isAlive

  /** The captured text, once the stream reached EOF; fails instead of returning partial output. */
  def result(): String =
    drain.join(deadline.toMillis)
    if !completed.get() then
      val wasRunning = drain.isAlive
      cancel()
      val reason = if wasRunning then s"did not reach EOF within ${deadline.toMillis} ms" else "could not be read"
      throw new MbtFailure(s"Output of `$name` $reason", failure.get())
    bytes.toString(StandardCharsets.UTF_8)

  /** Best-effort cancellation: the caller never waits for `close()`, so a stuck `close` or an
    * unresponsive reader can leave daemon threads behind.
    */
  def cancel(): Unit =
    val closer = new Thread(() =>
      try in.close()
      catch case _: java.io.IOException => ()
    )
    closer.setDaemon(true)
    closer.start()
    drain.interrupt()
    try drain.join(500)
    catch case _: InterruptedException => Thread.currentThread().interrupt()

private[quintconnect4s] object TraceFiles:
  /** Reads the ITF traces written by `quint --out-itf`, in a stable order. */
  def read(dir: Path): List[(String, List[ItfValue])] =
    list(dir).map { path =>
      val name = path.getFileName.toString
      name -> readStates(path)
    }

  private def list(dir: Path): List[Path] =
    val stream = Files.list(dir)
    try
      stream.iterator.asScala
        .filter(path => path.getFileName.toString.endsWith(".itf.json"))
        .toList
        .sortBy(_.getFileName.toString)
    finally stream.close()

  private def readStates(path: Path): List[ItfValue] =
    val text = Files.readString(path, StandardCharsets.UTF_8)
    val json = Json.parse(text).fold(error => throw new MbtFailure(s"Failed to parse ITF trace $path: $error"), identity)
    val value = ItfValue
      .fromJson(json)
      .fold(error => throw new MbtFailure(s"Failed to read ITF trace $path: $error"), identity)
    value.asRec.get("states") match
      case Some(ItfValue.ListV(states)) => states
      case other =>
        throw new MbtFailure(s"Expected `states` to be a list in $path, got ${other.map(_.render).getOrElse("<missing>")}")

private[quintconnect4s] object TempDir:
  def using[A](prefix: String)(body: Path => A): A = usingWith(prefix, delete)(body)

  /** Same as [[using]], with the cleanup step injectable so tests can force a failure. */
  private[quintconnect4s] def usingWith[A](prefix: String, clean: Path => Unit)(body: Path => A): A =
    val dir = Files.createTempDirectory(prefix)
    var primary: Throwable = null
    try body(dir)
    catch
      // Catch everything, interruption included, so a nonfatal cleanup failure cannot mask it.
      case error =>
        primary = error
        throw error
    finally
      try clean(dir)
      catch
        case NonFatal(cleanupError) =>
          if primary != null then primary.addSuppressed(cleanupError)
          else throw new MbtFailure(s"Failed to delete the temporary trace directory $dir", cleanupError)

  private def delete(dir: Path): Unit =
    import scala.util.Using
    val failures = scala.collection.mutable.ListBuffer.empty[Throwable]
    Using.resource(Files.walk(dir)) { stream =>
      stream.iterator.asScala.toList.sortBy(_.getNameCount).reverse.foreach { path =>
        try Files.deleteIfExists(path)
        catch case error: java.io.IOException => failures += error
      }
    }
    if failures.nonEmpty then
      val error = new java.io.IOException(s"Failed to delete ${failures.length} entries under $dir")
      failures.foreach(error.addSuppressed)
      throw error

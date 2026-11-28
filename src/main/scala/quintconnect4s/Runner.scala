package quintconnect4s

import java.nio.file.Paths
import scala.concurrent.duration.*

final case class RunOptions(
    seed: Option[String] = None,
    quint: List[String] = List("quint"),
    verbosity: Int = RunOptions.verbosityFromEnv,
    timeout: FiniteDuration = RunOptions.defaultTimeout
)

object RunOptions:
  val defaultTimeout: FiniteDuration = 10.minutes

  def verbosityFromEnv: Int = Option(System.getenv("MBT_VERBOSE")).flatMap(_.toIntOption).getOrElse(0)

final case class MbtReport(traces: Int, steps: Int)

/** Replays the traces generated from a Quint specification against a Scala implementation.
  *
  * This is the Scala counterpart of quint-connect's `run_test`: it generates traces with `quint run`
  * or `quint test`, replays every step through a [[Driver]], and compares the implementation state
  * with the specification state after each step. Divergences surface as [[MbtFailure]], which any
  * test framework (munit, JUnit, ScalaTest, weaver) reports as a failed test.
  */
object QuintConnect:

  /** Whether the Quint CLI can be executed, so that suites can skip rather than fail. */
  def available(options: RunOptions = RunOptions()): Boolean = Process.available(options.quint)

  /** Generates traces from `spec` and replays them, printing progress to stdout (and a
    * reproduction hint to stderr on failure). States must have value equality (see [[replay]]).
    *
    * @throws MbtFailure on divergence, on a failing `quint` call, on a timeout, or when the traces
    *                   cannot be read; the message carries the seed to reproduce the run.
    */
  def run[S](
      spec: QuintSpec,
      newDriver: () => Driver[S],
      options: RunOptions = RunOptions()
  )(using decoder: Decoder[S]): MbtReport =
    val seed    = Seed.resolve(options.seed)
    val verbose = options.verbosity

    out(verbose, 0, s"== Running model based tests for ${spec.spec}")
    out(verbose, 0, s"   Generating ${spec.traces} traces using `$seed` as random seed ...")

    try
      TempDir.using("quintconnect4s-") { dir =>
        val command = spec.command(seed, dir, options.quint)
        out(verbose, 2, s"   ${command.mkString(" ")}")

        val result = Process.run(command, Paths.get("."), options.timeout)
        if !result.isSuccess then
          throw new MbtFailure(s"`${command.head}` returned a non-zero exit code:\n${result.output}")

        val report = replay(TraceFiles.read(dir), newDriver, verbose)
        out(verbose, 0, s"   [OK] ${spec.spec} (${report.traces} traces, ${report.steps} steps)")
        report
      }
    catch
      case error: MbtFailure =>
        System.err.println(s"   [FAIL] ${spec.spec}")
        System.err.println(s"   Reproduce this error with QUINT_SEED=$seed")
        throw new MbtFailure(
          s"${error.getMessage}\n\nReproduce this error with QUINT_SEED=$seed",
          error
        )

  /** Replays traces that were generated beforehand.
    *
    * States are compared with universal equality, so their fields must have value equality too
    * (case classes and enums are the usual choice; prefer `Vector` over `Array`).
    *
    * @param traces trace file name and the states of that trace, in order
    */
  def replay[S](
      traces: List[(String, List[ItfValue])],
      newDriver: () => Driver[S],
      verbosity: Int = 0
  )(using decoder: Decoder[S]): MbtReport =
    if traces.isEmpty then
      throw new MbtFailure(
        "There are no traces to replay.\n" +
          "Please check your specification and/or your test configuration."
      )

    out(verbosity, 1, "   Replaying traces ...")

    var steps = 0
    traces.zipWithIndex.foreach { case ((name, states), index) =>
      val trace = index + 1
      out(verbosity, 1, s"   [Trace $trace] $name")
      if states.isEmpty then throw new MbtFailure(s"Trace `$name` has no states to replay.")
      val driver = newDriver()
      states.zipWithIndex.foreach { case (state, stepIndex) =>
        val step = Step.fromState(state, driver.config)
        if step.actionTaken.isEmpty then
          throw new MbtFailure(
            "An anonymous action was found!\n" +
              "Please make sure all actions in the specification are properly named."
          )
        out(verbosity, 1, s"      [Step $stepIndex] ${step.actionTaken}")
        if verbosity >= 2 then out(verbosity, 2, indent(step.toString, "      "))
        runStep(driver, step, trace, stepIndex)
        checkState(driver, step, trace, stepIndex)
        steps += 1
      }
    }

    out(verbosity, 1, s"   Replayed ${traces.length} traces, $steps steps")
    MbtReport(traces.length, steps)

  private def runStep[S](driver: Driver[S], step: Step, trace: Int, at: Int): Unit =
    try driver.step(step)
    catch
      case error: MbtFailure =>
        throw new MbtFailure(
          s"${error.getMessage}\n\nDuring trace $trace, step $at (action `${step.actionTaken}`)",
          error
        )

  private def checkState[S](driver: Driver[S], step: Step, trace: Int, at: Int)(using decoder: Decoder[S]): Unit =
    val specState = decoder.decode(step.state) match
      case Right(value) => value
      case Left(error)  =>
        throw new MbtFailure(
          s"Failed to decode the specification state: $error\n\nDuring trace $trace, step $at (action `${step.actionTaken}`)"
        )

    val driverState = driver.state
    if specState != driverState then
      val diff = Diff.unified(Pretty.render(specState), Pretty.render(driverState))
      throw new MbtFailure(
        s"""Specification and implementation states diverge.
           |
           |$diff
           |
           |During trace $trace, step $at (action `${step.actionTaken}`)""".stripMargin
      )

  private def out(verbosity: Int, level: Int, message: String): Unit =
    if verbosity >= level then println(message)

  private def indent(message: String, pad: String): String =
    pad + message.replace("\n", "\n" + pad)

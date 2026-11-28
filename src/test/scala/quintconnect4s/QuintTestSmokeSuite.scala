package quintconnect4s

final case class CounterState(n: Int) derives Decoder

final class CounterDriver extends Driver[CounterState]:
  private var n = 0

  def state: CounterState = CounterState(n)

  override def config: Config = Config(nondet = List("lastAction"))

  def step(step: Step): Unit = step.actionTaken match
    case "Init" => n = 0
    case "Inc"  => n += 1
    case "Dec"  => n -= 1
    case _       => throw step.unknownAction

/** Covers the `quint test` path: no `mbt::` variables, the action is recorded in the state. */
class QuintTestSmokeSuite extends munit.FunSuite:

  private val spec = "src/test/resources/counter.qnt"

  test("replays the selected test of a `quint test` run") {
    if !QuintConnect.available() then
      val reason = "the quint CLI is not on the PATH, so the model-based test did not run"
      if sys.env.get("QUINTCONNECT4S_REQUIRE_QUINT").contains("1") then fail(s"$reason (QUINTCONNECT4S_REQUIRE_QUINT=1)")
      System.err.println(s"[quint-connect-4s] skipped: $reason")
      assume(false, reason)

    val long = QuintConnect.run(QuintSpec.Test(spec, test = "happyPath", maxSamples = Some(1)), () => new CounterDriver)
    assertEquals(long.traces, 1)
    assertEquals(long.steps, 3)

    // `happy` and `happyPath` differ only by suffix: the anchored match must pick the shorter one.
    val short = QuintConnect.run(QuintSpec.Test(spec, test = "happy", maxSamples = Some(1)), () => new CounterDriver)
    assertEquals(short.steps, 2)
  }

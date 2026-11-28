package quintconnect4s

/** Replays fixed traces, so that the runner's success *and* failure paths are pinned down. */
class ReplaySuite extends munit.FunSuite:

  private val traces = List(
    "fixed.itf.json" -> List(
      TestItf("""{
        |  "amount": { "#bigint": "0" },
        |  "mbt::actionTaken": "init",
        |  "mbt::nondetPicks": {}
        |}""".stripMargin),
      TestItf("""{
        |  "amount": { "#bigint": "5" },
        |  "mbt::actionTaken": "Charge",
        |  "mbt::nondetPicks": { "id": { "tag": "Some", "value": { "#bigint": "5" } } }
        |}""".stripMargin)
    )
  )

  final class OrderDriver extends Driver[OrderState]:
    private var amount = 0
    def state: OrderState = OrderState(amount)
    def step(step: Step): Unit = step.actionTaken match
      case "init"   => amount = 0
      case "Charge" => amount += step.param[Int]("id")
      case _       => throw step.unknownAction

  final class WrongDriver extends Driver[OrderState]:
    def state: OrderState = OrderState(1)
    def step(step: Step): Unit = ()

  /** Ignores `init` on purpose: it only passes when every trace gets a fresh instance. */
  final class LeakyDriver extends Driver[OrderState]:
    private var amount = 0
    def state: OrderState = OrderState(amount)
    def step(step: Step): Unit = step.actionTaken match
      case "init"   => ()
      case "Charge" => amount += step.param[Int]("id")
      case _       => throw step.unknownAction

  test("replays every state and compares the implementation after each step") {
    val report = QuintConnect.replay(traces, () => new OrderDriver)
    assertEquals(report.traces, 1)
    assertEquals(report.steps, 2)
  }

  test("fails at the diverging step and shows a diff") {
    val message = intercept[MbtFailure](QuintConnect.replay(traces, () => new WrongDriver)).getMessage
    assert(clue(message).contains("states diverge"))
    assert(clue(message).contains("During trace 1, step 0"))
    assert(clue(message).contains("- OrderState(amount = 0)"))
    assert(clue(message).contains("+ OrderState(amount = 1)"))
  }

  test("gives every trace a fresh driver") {
    var created = 0
    val report = QuintConnect.replay(
      traces ++ traces,
      () => {
        created += 1
        new OrderDriver
      }
    )
    assertEquals(created, 2)
    assertEquals(report.traces, 2)
    assertEquals(report.steps, 4)
  }

  test("driver state does not leak between traces") {
    val report = QuintConnect.replay(traces ++ traces, () => new LeakyDriver)
    assertEquals(report.traces, 2)
    assertEquals(report.steps, 4)
  }

  test("fails when there is nothing to replay") {
    val message = intercept[MbtFailure](QuintConnect.replay(Nil, () => new OrderDriver)).getMessage
    assert(clue(message).contains("no traces"))
  }

  test("rejects a trace that carries no states") {
    val message = intercept[MbtFailure](QuintConnect.replay(List("empty.itf.json" -> Nil), () => new OrderDriver)).getMessage
    assert(clue(message).contains("empty.itf.json"))
    assert(clue(message).contains("no states"))
  }

  test("fails on anonymous actions") {
    val anonymous = List(
      "anonymous.itf.json" -> List(TestItf("""{ "mbt::actionTaken": "", "mbt::nondetPicks": {} }"""))
    )
    val message = intercept[MbtFailure](QuintConnect.replay(anonymous, () => new OrderDriver)).getMessage
    assert(clue(message).contains("anonymous action"))
  }

  test("fails when the driver does not implement an action") {
    val unimplemented = List(
      "unimplemented.itf.json" -> List(TestItf("""{ "mbt::actionTaken": "Explode", "mbt::nondetPicks": {} }"""))
    )
    val message = intercept[MbtFailure](QuintConnect.replay(unimplemented, () => new OrderDriver)).getMessage
    assert(clue(message).contains("Unimplemented action `Explode`"))
    assert(clue(message).contains("During trace 1, step 0"))
  }

  test("fails when the trace state cannot be decoded") {
    val undecodable = List(
      "undecodable.itf.json" -> List(TestItf("""{ "amount": "nope", "mbt::actionTaken": "init", "mbt::nondetPicks": {} }"""))
    )
    val message = intercept[MbtFailure](QuintConnect.replay(undecodable, () => new OrderDriver)).getMessage
    assert(clue(message).contains("Failed to decode the specification state"))
    assert(clue(message).contains("amount"))
  }

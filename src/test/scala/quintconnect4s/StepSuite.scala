package quintconnect4s

final case class OrderState(amount: Int) derives Decoder

class StepSuite extends munit.FunSuite:

  private val traceState = TestItf(
    """{
      |  "#meta": { "index": 1 },
      |  "amount": { "#bigint": "10" },
      |  "mbt::actionTaken": "Charge",
      |  "mbt::nondetPicks": {
      |    "id": { "tag": "Some", "value": { "#bigint": "7" } },
      |    "note": { "tag": "None", "value": { "#tup": [] } }
      |  }
      |}""".stripMargin
  )

  test("extracts the action, the nondet picks and the state") {
    val step = Step.fromState(traceState, Config())
    assertEquals(step.actionTaken, "Charge")
    assertEquals(step.param[Int]("id"), 7)
    assertEquals(step.opt[String]("note"), None)
    assertEquals(step.state.asRec.get("amount"), Some(ItfValue.Num(BigInt(10))): Option[ItfValue])
    assert(!step.state.asRec.contains("mbt::actionTaken"))
    assert(!step.state.asRec.contains("mbt::nondetPicks"))
  }

  test("reports unknown nondet picks") {
    val step = Step.fromState(traceState, Config())
    val error = intercept[MbtFailure](step.param[Int]("missing"))
    assert(clue(error.getMessage).contains("Unknown nondet pick"))
  }

  test("does not treat a malformed pick as absent") {
    val malformed = TestItf("""{
      |  "mbt::actionTaken": "Charge",
      |  "mbt::nondetPicks": { "id": { "tag": "Some", "value": "nope" } }
      |}""".stripMargin)
    val step = Step.fromState(malformed, Config())
    assert(clue(intercept[MbtFailure](step.param[Int]("id")).getMessage).contains("Failed to decode nondet pick"))
    assert(clue(intercept[MbtFailure](step.opt[Int]("id")).getMessage).contains("Failed to decode nondet pick"))
    assertEquals(step.opt[String]("id"), Some("nope"))
  }

  test("reports a Some pick that carries no value") {
    val malformed = TestItf("""{
      |  "mbt::actionTaken": "Charge",
      |  "mbt::nondetPicks": { "id": { "tag": "Some" } }
      |}""".stripMargin)
    val error = intercept[MbtFailure](Step.fromState(malformed, Config()))
    assert(clue(error.getMessage).contains("Malformed nondet pick `id`"))
  }

  test("reports a None pick that carries a payload") {
    val malformed = TestItf("""{
      |  "mbt::actionTaken": "Charge",
      |  "mbt::nondetPicks": { "id": { "tag": "None", "value": { "x": { "#bigint": "1" } } } }
      |}""".stripMargin)
    val error = intercept[MbtFailure](Step.fromState(malformed, Config()))
    assert(clue(error.getMessage).contains("Malformed nondet pick `id`"))
  }

  test("reports missing mbt variables") {
    val error = intercept[MbtFailure](Step.fromState(TestItf("""{"amount":{"#bigint":"1"}}"""), Config()))
    assert(clue(error.getMessage).contains("mbt::actionTaken"))
  }

  test("accepts anonymous actions so that the runner can report them") {
    val step = Step.fromState(TestItf("""{ "mbt::actionTaken": "", "mbt::nondetPicks": {} }"""), Config())
    assertEquals(step.actionTaken, "")
  }

  test("honours nested config paths") {
    val nested = TestItf(
      """{
        |  "global": {
        |    "choice": { "tag": "Charge", "value": { "amount": { "#bigint": "5" } } },
        |    "state": { "amount": { "#bigint": "5" } }
        |  }
        |}""".stripMargin
    )
    val step = Step.fromState(nested, Config(state = List("global", "state"), nondet = List("global", "choice")))
    assertEquals(step.actionTaken, "Charge")
    assertEquals(step.param[Int]("amount"), 5)
    assertEquals(step.state.asRec.get("amount"), Some(ItfValue.Num(BigInt(5))): Option[ItfValue])
  }

  test("dispatch decodes the action ADT from the nondet picks") {
    val step = new Step("Authorize", new Picks(Map("clientId" -> ItfValue.Str("abc"))), ItfValue.Rec(Map.empty))
    assertEquals(step.dispatch[OAuthAction], OAuthAction.Authorize("abc", None))
  }

  test("dispatch rejects actions that the ADT does not declare") {
    val step = new Step("Explode", new Picks(Map.empty), ItfValue.Rec(Map.empty))
    assert(clue(intercept[MbtFailure](step.dispatch[OAuthAction]).getMessage).contains("Explode"))
  }

  test("decodes the specification state into the state type") {
    val step = Step.fromState(traceState, Config())
    assertEquals(summon[Decoder[OrderState]].decode(step.state), Right(OrderState(10)))
  }

  test("state types are comparable for the runner") {
    val step = Step.fromState(traceState, Config())
    val state = summon[Decoder[OrderState]].decode(step.state).getOrElse(fail("expected a state"))
    assertEquals(state, OrderState(10))
    assert(state != OrderState(11))
  }

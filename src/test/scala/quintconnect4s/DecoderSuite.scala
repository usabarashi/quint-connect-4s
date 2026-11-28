package quintconnect4s

enum Colour derives Decoder:
  case Red, Green

sealed trait Figure derives Decoder
object Figure:
  case object Dot extends Figure
  final case class Labelled(name: String) extends Figure

  given Decoder[Labelled] with
    def decode(value: ItfValue): Either[DecodeError, Labelled] = value match
      case ItfValue.Str(label) => Right(Labelled(label.toUpperCase))
      case other               => Left(DecodeError("", s"expected a label string, got ${other.render}"))

enum Shape derives Decoder:
  case Circle(radius: Int)
  case Rect(width: Int, height: Int)
  case Point

final case class Sample(id: String, shape: Shape, colour: Colour, tags: List[String], note: Option[String])
    derives Decoder

enum Payload derives Decoder:
  case Pair(payload: (Int, String))
  case Single(value: Int)
  case Empty

/** A nullary-only enum: its decoder accepts an explicitly empty payload. */
enum Marker derives Decoder:
  case Flag


/** The action ADT that `Step.dispatch` decodes, one case class per Quint action. */
enum OAuthAction derives Decoder:
  case Authorize(clientId: String, redirect: Option[String])
  case Revoke(token: String)
  case Sweep

class DecoderSuite extends munit.FunSuite:

  test("decodes primitives") {
    assertEquals(summon[Decoder[Int]].decode(TestItf.num(7)), Right(7))
    assertEquals(summon[Decoder[Long]].decode(TestItf.num(7)), Right(7L))
    assertEquals(summon[Decoder[BigInt]].decode(TestItf.num(7)), Right(BigInt(7)))
    assertEquals(summon[Decoder[String]].decode(ItfValue.Str("x")), Right("x"))
    assertEquals(summon[Decoder[Boolean]].decode(ItfValue.Bool(true)), Right(true))
    assert(summon[Decoder[Int]].decode(ItfValue.Str("x")).isLeft)
    assert(summon[Decoder[Int]].decode(ItfValue.Num(BigInt("99999999999999999999"))).isLeft)
  }

  test("decodes lists in order") {
    assertEquals(
      summon[Decoder[List[Int]]].decode(TestItf("""[{"#bigint":"1"},{"#bigint":"2"},{"#bigint":"3"}]""")),
      Right(List(1, 2, 3))
    )
    assertEquals(
      summon[Decoder[Vector[String]]].decode(TestItf("""{"#set":["a"]}""")),
      Right(Vector("a"))
    )
  }

  test("decodes maps and tuples") {
    assertEquals(
      summon[Decoder[Map[Int, String]]].decode(TestItf("""{"#map":[[{"#bigint":"1"},"a"]]}""")),
      Right(Map(1 -> "a"))
    )
    assertEquals(
      summon[Decoder[(Int, String)]].decode(TestItf("""{"#tup":[{"#bigint":"1"},"a"]}""")),
      Right((1, "a"))
    )
  }

  test("decodes Quint options") {
    assertEquals(
      summon[Decoder[Option[Int]]].decode(TestItf("""{"tag":"None","value":{"#tup":[]}}""")),
      Right(None)
    )
    assertEquals(
      summon[Decoder[Option[Int]]].decode(TestItf("""{"tag":"Some","value":{"#bigint":"3"}}""")),
      Right(Some(3))
    )
  }

  test("derives a decoder for records and sum types") {
    val value = TestItf(
      """{
        |  "#meta": { "index": 3 },
        |  "id": "abc",
        |  "shape": { "tag": "Rect", "value": { "#tup": [ { "#bigint": "2" }, { "#bigint": "3" } ] } },
        |  "colour": { "tag": "Green", "value": { "#tup": [] } },
        |  "tags": [ "a", "b" ],
        |  "note": { "tag": "Some", "value": "hi" }
        |}""".stripMargin
    )
    assertEquals(
      summon[Decoder[Sample]].decode(value),
      Right(Sample("abc", Shape.Rect(2, 3), Colour.Green, List("a", "b"), Some("hi")))
    )
  }

  test("decodes single-payload and nullary variants") {
    assertEquals(
      summon[Decoder[Shape]].decode(TestItf("""{ "tag": "Circle", "value": { "#bigint": "4" } }""")),
      Right(Shape.Circle(4))
    )
    assertEquals(
      summon[Decoder[Shape]].decode(TestItf("""{ "tag": "Point", "value": { "#tup": [] } }""")),
      Right(Shape.Point)
    )
    assert(summon[Decoder[Shape]].decode(TestItf("""{ "tag": "Nope", "value": { "#tup": [] } }""")).isLeft)
  }

  test("keeps a single tuple payload distinct from positional arguments") {
    assertEquals(
      summon[Decoder[Payload]].decode(TestItf("""{"tag":"Pair","value":{"#tup":[{"#bigint":"1"},"x"]}}""")),
      Right(Payload.Pair((1, "x")))
    )
    assertEquals(
      summon[Decoder[Payload]].decode(TestItf("""{"tag":"Single","value":{"#bigint":"1"}}""")),
      Right(Payload.Single(1))
    )
    assertEquals(
      summon[Decoder[Payload]].decode(TestItf("""{"tag":"Empty","value":{"#tup":[]}}""")),
      Right(Payload.Empty)
    )
  }

  test("rejects payloads with the wrong number of values") {
    assert(summon[Decoder[Shape]].decode(TestItf("""{"tag":"Rect","value":{"#tup":[{"#bigint":"1"}]}}""")).isLeft)
    assert(
      summon[Decoder[Shape]]
        .decode(TestItf("""{"tag":"Rect","value":{"#tup":[{"#bigint":"1"},{"#bigint":"2"},{"#bigint":"3"}]}}"""))
        .isLeft
    )
    assert(summon[Decoder[Shape]].decode(TestItf("""{"tag":"Point","value":{"#bigint":"1"}}""")).isLeft)
    assert(
      summon[Decoder[Shape]]
        .decode(TestItf("""{"tag":"Circle","value":{"#tup":[{"#bigint":"1"},{"#bigint":"2"}]}}"""))
        .isLeft
    )
  }

  test("does not turn a malformed Some into None") {
    assert(summon[Decoder[Option[Int]]].decode(TestItf("""{"tag":"Some","value":"nope"}""")).isLeft)
    assert(summon[Decoder[Option[Int]]].decode(ItfValue.Str("nope")).isLeft)
  }

  test("requires a value inside Some, even when the element decoder accepts empty payloads") {
    // `Decoder[Unit]` accepts anything, so "some value" and "no value at all" must not collapse.
    assert(summon[Decoder[Option[Unit]]].decode(TestItf("""{"tag":"Some"}""")).isLeft)
    assertEquals(
      summon[Decoder[Option[Unit]]].decode(TestItf("""{"tag":"Some","value":{"#tup":[]}}""")),
      Right(Some(()))
    )
    assert(summon[Decoder[Option[Marker]]].decode(TestItf("""{"tag":"Some"}""")).isLeft)
    assertEquals(
      summon[Decoder[Option[Marker]]]
        .decode(TestItf("""{"tag":"Some","value":{"tag":"Flag","value":{"#tup":[]}}}""")),
      Right(Some(Marker.Flag))
    )
  }

  test("rejects a non-empty payload in None") {
    assert(summon[Decoder[Option[Int]]].decode(TestItf("""{"tag":"None","value":{"x":{"#bigint":"1"}}}""")).isLeft)
    assertEquals(summon[Decoder[Option[Int]]].decode(TestItf("""{"tag":"None"}""")), Right(None))
    assertEquals(
      summon[Decoder[Option[Int]]].decode(TestItf("""{"tag":"None","value":{"#tup":[]}}""")),
      Right(None)
    )
  }

  test("rejects a non-empty record payload for a nullary variant") {
    assert(summon[Decoder[Shape]].decode(TestItf("""{"tag":"Point","value":{"x":{"#bigint":"1"}}}""")).isLeft)
    assertEquals(
      summon[Decoder[Shape]].decode(TestItf("""{"tag":"Point","value":{}}""")),
      Right(Shape.Point)
    )
  }

  test("prefers an explicit child decoder over derivation") {
    assertEquals(
      summon[Decoder[Figure]].decode(TestItf("""{"tag":"Labelled","value":"abcd"}""")),
      Right(Figure.Labelled("ABCD"))
    )
    assert(summon[Decoder[Figure]].decode(TestItf("""{"tag":"Labelled","value":{"name":"abcd"}}""")).isLeft)
    assertEquals(
      summon[Decoder[Figure]].decode(TestItf("""{"tag":"Dot","value":{"#tup":[]}}""")),
      Right(Figure.Dot)
    )
  }

  test("reports missing fields with their path") {
    summon[Decoder[Sample]].decode(TestItf("""{"id":"abc"}""")) match
      case Left(error) => assert(clue(error.toString).contains("shape"))
      case Right(value) => fail(s"expected an error, got $value")
  }

  test("reports a wrong field type with its path") {
    val value = TestItf(
      """{
        |  "id": "abc",
        |  "shape": { "tag": "Point", "value": { "#tup": [] } },
        |  "colour": { "tag": "Red", "value": { "#tup": [] } },
        |  "tags": [ 1 ],
        |  "note": { "tag": "None", "value": { "#tup": [] } }
        |}""".stripMargin
    )
    summon[Decoder[Sample]].decode(value) match
      case Left(error) => assert(clue(error.toString).contains("tags"))
      case Right(value) => fail(s"expected an error, got $value")
  }

package quintconnect4s

class ItfSuite extends munit.FunSuite:

  test("reads the encodings Quint emits") {
    assertEquals(TestItf("""{"#bigint":"42"}"""), ItfValue.Num(BigInt(42)): ItfValue)
    assertEquals(
      TestItf("""{"#tup":[{"#bigint":"1"},"x"]}"""),
      ItfValue.Tuple(List(ItfValue.Num(1), ItfValue.Str("x"))): ItfValue
    )
    assertEquals(
      TestItf("""{"#map":[[{"#bigint":"1"},"a"]]}"""),
      ItfValue.MapV(List((ItfValue.Num(1), ItfValue.Str("a")))): ItfValue
    )
    assertEquals(
      TestItf("""{"#set":["a","b"]}"""),
      ItfValue.SetV(Set(ItfValue.Str("a"), ItfValue.Str("b"))): ItfValue
    )
    assertEquals(
      TestItf("""["Set",["a"]]"""),
      ItfValue.ListV(List(ItfValue.Str("Set"), ItfValue.ListV(List(ItfValue.Str("a"))))): ItfValue
    )
    assertEquals(
      TestItf("""[{"#bigint":"1"},{"#bigint":"2"}]"""),
      ItfValue.ListV(List(ItfValue.Num(1), ItfValue.Num(2))): ItfValue
    )
    assertEquals(
      TestItf("""{"x":true,"y":{"z":"s"}}"""),
      ItfValue.Rec(Map("x" -> ItfValue.Bool(true), "y" -> ItfValue.Rec(Map("z" -> ItfValue.Str("s"))))): ItfValue
    )
  }

  test("reads sum types as records with a tag") {
    val value = TestItf("""{"tag":"Occupied","value":{"tag":"X","value":{"#tup":[]}}}""")
    assertEquals(
      value,
      ItfValue.Rec(
        Map(
          "tag"   -> ItfValue.Str("Occupied"),
          "value" -> ItfValue.Rec(Map("tag" -> ItfValue.Str("X"), "value" -> ItfValue.Tuple(Nil)))
        )
      ): ItfValue
    )
  }

  test("parses string escapes") {
    assertEquals(TestItf("""{"s":"a\"b\\c\u00e9"}""").asRec("s"), ItfValue.Str("a\"b\\cé"))
  }

  test("rejects malformed JSON") {
    assert(Json.parse("""{"a":}""").isLeft)
    assert(Json.parse("""{"a":1} trailing""").isLeft)
    assert(Json.parse("""{"a":1""").isLeft)
  }

  test("rejects malformed unicode escapes") {
    assert(Json.parse("""{"s":"\u+041"}""").isLeft)
    assert(Json.parse("""{"s":"\u12"}""").isLeft)
    assert(Json.parse("""{"s":"\uZZZZ"}""").isLeft)
    assert(Json.parse("""{"s":"\u00e9"}""").isRight)
  }

  test("rejects a malformed map entry") {
    assert(Json.parse("""{"#map":[[{"#bigint":"1"}]]}""").flatMap(ItfValue.fromJson).isLeft)
    assert(Json.parse("""{"#map":[{"#bigint":"1"}]}""").flatMap(ItfValue.fromJson).isLeft)
    assert(Json.parse("""{"#map":[]}""").flatMap(ItfValue.fromJson).isRight)
  }

  test("rejects a malformed #bigint") {
    assert(Json.parse("""{"#bigint":"abc"}""").flatMap(ItfValue.fromJson).isLeft)
    assert(Json.parse("""{"#bigint":1.5}""").flatMap(ItfValue.fromJson).isLeft)
    assert(Json.parse("""{"#bigint":"1.5"}""").flatMap(ItfValue.fromJson).isLeft)
  }

  test("keeps integers beyond the Long range") {
    assertEquals(
      TestItf("""{"#bigint":"-184467440737095516160"}"""),
      ItfValue.Num(BigInt("-184467440737095516160")): ItfValue
    )
  }

  test("rejects floats, since Quint only has integers") {
    assert(Json.parse("""1.5""").flatMap(ItfValue.fromJson).isLeft)
  }

  test("drops hashtag metadata keys from records") {
    assertEquals(TestItf("""{"#meta":{"index":0},"x":true}"""), ItfValue.Rec(Map("x" -> ItfValue.Bool(true))): ItfValue)
  }

  test("unwraps Some and None") {
    assertEquals(
      TestItf("""{"tag":"Some","value":{"#bigint":"3"}}""").unwrapOption,
      Right(Some(ItfValue.Num(3))): Either[DecodeError, Option[ItfValue]]
    )
    assertEquals(
      TestItf("""{"tag":"None","value":{"#tup":[]}}""").unwrapOption,
      Right(None): Either[DecodeError, Option[ItfValue]]
    )
    assertEquals(
      ItfValue.Str("x").unwrapOption,
      Right(Some(ItfValue.Str("x"))): Either[DecodeError, Option[ItfValue]]
    )
  }

  test("reports a Some that carries no value") {
    assert(TestItf("""{"tag":"Some"}""").unwrapOption.isLeft)
    assert(TestItf("""{"tag":"Some","value":{"#tup":[]}}""").unwrapOption.isRight)
  }

  test("rejects a None that carries a payload") {
    assert(TestItf("""{"tag":"None","value":{"x":{"#bigint":"1"}}}""").unwrapOption.isLeft)
    assertEquals(TestItf("""{"tag":"None"}""").unwrapOption, Right(None): Either[DecodeError, Option[ItfValue]])
    assertEquals(
      TestItf("""{"tag":"None","value":{"#tup":[]}}""").unwrapOption,
      Right(None): Either[DecodeError, Option[ItfValue]]
    )
  }

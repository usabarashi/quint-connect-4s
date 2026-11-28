package quintconnect4s

class SeedSuite extends munit.FunSuite:

  test("keeps a seed that fits in an unsigned 64-bit integer") {
    assertEquals(Seed.resolve(Some("42")), "42")
    assertEquals(Seed.resolve(Some(" 42 ")), "42")
    assertEquals(Seed.resolve(Some("18446744073709551615")), "18446744073709551615")
    assertEquals(Seed.resolve(Some("0")), "0")
  }

  test("normalises leading zeros") {
    assertEquals(Seed.resolve(Some("00042")), "42")
    assertEquals(Seed.resolve(Some("0")), "0")
    assertEquals(Seed.resolve(Some("0000")), "0")
  }

  test("rejects seeds that quint's evaluator cannot parse") {
    for seed <- List("-1", "abc", "", "1.5", "18446744073709551616", "99999999999999999999999999") do
      val error = intercept[MbtFailure](Seed.resolve(Some(seed)))
      assert(clue(error.getMessage).contains("unsigned 64-bit"))
  }

  test("bounds the rejected seed in the message") {
    val error = intercept[MbtFailure](Seed.resolve(Some("-" * 100)))
    assert(clue(error.getMessage).length < 120)
    assert(clue(error.getMessage).contains("..."))
  }

  test("generates a decimal seed that quint's evaluator accepts") {
    val seeds = List.fill(200)(Seed.randomSeed)
    assert(seeds.forall(_.matches("[0-9]+")), clue(seeds.filterNot(_.matches("[0-9]+"))))
    assert(seeds.map(BigInt(_)).forall(_ <= (BigInt(1) << 64) - 1))
  }

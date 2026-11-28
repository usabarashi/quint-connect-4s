package quintconnect4s

private final case class Inner(a: Int, b: String)
private final case class Outer(name: String, inner: Inner, items: List[Int])

class ShowSuite extends munit.FunSuite:

  test("pretty prints nested case classes line by line") {
    assertEquals(
      Pretty.render(Outer("x", Inner(1, "y"), List(1, 2))),
      """Outer(
        |  name = "x",
        |  inner = Inner(a = 1, b = "y"),
        |  items = List(1, 2)
        |)""".stripMargin
    )
  }

  test("names nullary enum cases") {
    assertEquals(Pretty.render(Colour.Red), "Red")
    assertEquals(Pretty.render(Colour.Green), "Green")
  }

  test("escapes strings so unequal states render differently") {
    val plain   = Pretty.render(List("a", "b"))
    val escaped = Pretty.render(List("a\", \"b"))

    assertNotEquals(plain, escaped)
    assert(clue(escaped).contains("\\\""), "quotes are escaped")
    assert(clue(Pretty.render("a\nb")).contains("\\n"))
    assert(!Pretty.render("a\nb").contains('\n'), "a newline must not break the line layout")
  }

  test("renders maps and sets in a canonical order") {
    val one = scala.collection.immutable.ListMap("b" -> 2, "a" -> 1)
    val two = scala.collection.immutable.ListMap("a" -> 1, "b" -> 2)

    assertEquals(Pretty.render(one), Pretty.render(two))
    assertEquals(Pretty.render(Set(3, 1, 2)), Pretty.render(Set(2, 3, 1)))
  }

  test("renders mutable sets in a canonical order") {
    val forward  = scala.collection.mutable.LinkedHashSet(3, 1, 2)
    val backward = scala.collection.mutable.LinkedHashSet(2, 1, 3)

    assertEquals(Pretty.render(forward), Pretty.render(backward))
  }

  test("renders each nested value exactly once") {
    val calls = new java.util.concurrent.atomic.AtomicInteger(0)
    final class Leaf:
      override def toString: String =
        calls.incrementAndGet()
        "leaf"

    val rendered = Pretty.render(Map("outer" -> Map("inner" -> new Leaf)))

    assertEquals(calls.get(), 1, clue(rendered))
    assert(clue(rendered).contains("\"inner\" -> leaf"))
  }

  test("renders nested collections once each") {
    assertEquals(
      Pretty.render(Map("outer" -> Map("inner" -> 1))),
      """Map(
        |  "outer" -> Map("inner" -> 1)
        |)""".stripMargin
    )
  }

  test("lists deletions before insertions for a replaced line") {
    val changed = Diff
      .unified("old\ntail", "new\ntail")
      .linesIterator
      .filter(line => line.startsWith("- ") || line.startsWith("+ "))
      .toList

    assertEquals(changed, List("- old", "+ new"))
  }

  test("uses zero-length ranges when one side of a hunk is empty") {
    assert(clue(Diff.unified("", "x", context = 0)).contains("@@ -0,0 +1,1 @@"))
    assert(clue(Diff.unified("x", "", context = 0)).contains("@@ -1,1 +0,0 @@"))
  }

  test("rejects a negative context") {
    intercept[IllegalArgumentException](Diff.unified("a", "b", context = -1))
  }

  test("renders maps one entry per line when they hold records") {
    assertEquals(
      Pretty.render(Map(1 -> Inner(1, "y"))),
      """Map(
        |  1 -> Inner(a = 1, b = "y")
        |)""".stripMargin
    )
  }

  test("diff marks only the changed line") {
    val diff = Diff.unified("a\nb\nc", "a\nB\nc")
    assert(clue(diff).contains("- b"))
    assert(clue(diff).contains("+ B"))
    assert(clue(diff).contains("  a"))
  }

  test("diff reports agreement") {
    assertEquals(Diff.unified("a", "a"), "specification and implementation agree")
  }

  test("diff shows the position of the hunk") {
    val diff = Diff.unified("a\nb", "a\nc")
    assert(clue(diff).contains("@@ -1,2 +1,2 @@"))
  }

package quintconnect4s

/** Renders case classes, enums and collections as an indented tree.
  *
  * The output is deliberately line oriented: [[Diff]] lines each leaf up, so that a divergence in a
  * single field of a deep state shows up as a one-line change instead of a whole-value replacement.
  */
object Pretty:
  /** Rendered once, with the flag the layout needs, so nested values are never rendered twice. */
  private final case class Element(prefix: String, rendered: String, scalar: Boolean)

  def render(value: Any): String = renderAt(value, 0)

  private def element(value: Any, prefix: String, indent: Int): Element =
    Element(prefix, renderAt(value, indent), isScalar(value))

  private def renderAt(value: Any, indent: Int): String = value match
    case null      => "null"
    case s: String => renderString(s)
    case m: scala.collection.Map[?, ?] =>
      val elements = m.toList
        .map((k, v) => (renderAt(k, indent + 1), renderAt(v, indent + 1), isScalar(v)))
        .sortBy((key, rendered, _) => (key, rendered))
        .map((key, rendered, scalar) => Element(s"$key -> ", rendered, scalar))
      renderContainer("Map(", ")", elements, indent)
    case it: Iterable[?] =>
      val name  = collectionName(it)
      val items = it.toList.map(value => element(value, "", indent + 1))
      // Sets have no order of their own, so sort them by what is actually printed.
      val elements = if it.isInstanceOf[scala.collection.Set[?]] then items.sortBy(_.rendered) else items
      renderContainer(s"$name(", ")", elements, indent)
    case p: Product if p.productArity == 0 => String.valueOf(p)
    case p: Product if p.isInstanceOf[Tuple] =>
      val elements = (0 until p.productArity).toList.map(i => element(p.productElement(i), "", indent + 1))
      renderContainer("(", ")", elements, indent)
    case p: Product =>
      val elements = (0 until p.productArity).toList.map { i =>
        val label = fieldLabel(p, i)
        element(p.productElement(i), if label.isEmpty then "" else s"$label = ", indent + 1)
      }
      renderContainer(s"${p.productPrefix}(", ")", elements, indent)
    case other => String.valueOf(other)

  /** Escapes quotes, backslashes and control characters, so two different strings never print alike. */
  private def renderString(value: String): String =
    val builder = new StringBuilder("\"")
    value.foreach {
      case '"'  => builder.append("\\\"")
      case '\\' => builder.append("\\\\")
      case '\n' => builder.append("\\n")
      case '\r' => builder.append("\\r")
      case '\t' => builder.append("\\t")
      case c if c.isControl =>
        builder.append("\\u").append(String.format("%04x", Integer.valueOf(c.toInt)))
      case c => builder.append(c)
    }
    builder.append('"').toString

  private def renderContainer(open: String, close: String, elements: List[Element], indent: Int): String =
    if elements.isEmpty then s"$open$close"
    else if elements.forall(element => element.scalar) then
      s"$open${elements.map(element => element.prefix + element.rendered).mkString(", ")}$close"
    else
      val pad = "  " * (indent + 1)
      elements
        .map(element => s"$pad${element.prefix}${element.rendered}")
        .mkString(s"$open\n", ",\n", s"\n${"  " * indent}$close")

  private def isScalar(value: Any): Boolean = value match
    case null                                                            => true
    case _: String | _: Boolean | _: Byte | _: Short | _: Int | _: Long => true
    case _: Float | _: Double | _: BigInt                                => true
    case p: Product if p.productArity == 0                               => true
    case _                                                               => false

  private def fieldLabel(p: Product, index: Int): String =
    if p.isInstanceOf[Tuple] then ""
    else
      try p.productElementName(index)
      catch case _: UnsupportedOperationException => ""

  private def collectionName(value: Iterable[?]): String = value match
    case _: scala.collection.Set[?]    => "Set"
    case _: List[?]                    => "List"
    case _: Vector[?]                  => "Vector"
    case _: scala.collection.Seq[?]    => "Seq"
    case other                         => other.getClass.getSimpleName.stripSuffix("$")

object Diff:
  private enum Op:
    case Keep(line: String)
    case Delete(line: String)
    case Insert(line: String)

    def isKeep: Boolean = this match
      case Keep(_) => true
      case _       => false

    def isDelete: Boolean = this match
      case Delete(_) => true
      case _         => false

    def isInsert: Boolean = this match
      case Insert(_) => true
      case _         => false

  private val MaxLines = 1200

  def unified(
      expected: String,
      actual: String,
      context: Int = 3,
      headerExpected: String = "specification",
      headerActual: String = "implementation"
  ): String =
    require(context >= 0, s"diff context must be non-negative, got $context")
    val left  = expected.linesIterator.toVector
    val right = actual.linesIterator.toVector
    if left == right then s"$headerExpected and $headerActual agree"
    else if left.length > MaxLines || right.length > MaxLines then
      s"""--- $headerExpected
         |${left.map(line => s"- $line").mkString("\n")}
         |+++ $headerActual
         |${right.map(line => s"+ $line").mkString("\n")}""".stripMargin
    else
      val ops = diff(left, right)
      val sb  = new StringBuilder
      sb.append("--- ").append(headerExpected).append('\n')
      sb.append("+++ ").append(headerActual).append('\n')
      for (from, to) <- hunks(ops, context) do
        val start         = math.max(0L, from.toLong - context.toLong).toInt
        val end           = math.min(ops.length.toLong, to.toLong + context.toLong + 1L).toInt
        val consumedLeft  = ops.take(start).count(op => op.isKeep || op.isDelete)
        val consumedRight = ops.take(start).count(op => op.isKeep || op.isInsert)
        val hunk          = ops.slice(start, end)
        val leftLength    = hunk.count(op => op.isKeep || op.isDelete)
        val rightLength   = hunk.count(op => op.isKeep || op.isInsert)
        // A zero-length range names the line before the hunk, so the two sides differ by one there.
        val leftStart  = if leftLength == 0 then consumedLeft else consumedLeft + 1
        val rightStart = if rightLength == 0 then consumedRight else consumedRight + 1
        sb.append(s"@@ -$leftStart,$leftLength +$rightStart,$rightLength @@\n")
        hunk.foreach {
          case Op.Keep(line)   => sb.append("  ").append(line).append('\n')
          case Op.Delete(line) => sb.append("- ").append(line).append('\n')
          case Op.Insert(line) => sb.append("+ ").append(line).append('\n')
        }
      sb.result()

  private def hunks(ops: Vector[Op], context: Int): List[(Int, Int)] =
    val changed = ops.indices.filter(i => !ops(i).isKeep)
    if changed.isEmpty then Nil
    else
      val ranges = scala.collection.mutable.ListBuffer.empty[(Int, Int)]
      var start  = changed.head
      var last   = changed.head
      changed.tail.foreach { i =>
        if i.toLong - last.toLong <= 2L * context + 1L then last = i
        else
          ranges += ((start, last))
          start = i
          last = i
      }
      ranges += ((start, last))
      ranges.toList

  private def diff(left: Vector[String], right: Vector[String]): Vector[Op] =
    val n     = left.length
    val m     = right.length
    val table = Array.fill(n + 1, m + 1)(0)
    var i     = n - 1
    while i >= 0 do
      var j = m - 1
      while j >= 0 do
        table(i)(j) =
          if left(i) == right(j) then table(i + 1)(j + 1) + 1
          else math.max(table(i + 1)(j), table(i)(j + 1))
        j -= 1
      i -= 1

    val ops = Vector.newBuilder[Op]
    var row = 0
    var col = 0
    while row < n || col < m do
      if row < n && col < m && left(row) == right(col) then
        ops += Op.Keep(left(row))
        row += 1
        col += 1
      else if col < m && (row >= n || table(row)(col + 1) > table(row + 1)(col)) then
        ops += Op.Insert(right(col))
        col += 1
      else
        ops += Op.Delete(left(row))
        row += 1
    ops.result()

package quintconnect4s

final case class DecodeError(path: String, message: String):
  def prepend(segment: String): DecodeError =
    DecodeError(if path.isEmpty then segment else s"$segment.$path", message)

  override def toString: String =
    if path.isEmpty then message else s"$path: $message"

/** A minimal JSON AST. Used only to read ITF traces. */
private[quintconnect4s] enum Json:
  case JNull
  case JBool(value: Boolean)
  case JNum(raw: String)
  case JStr(value: String)
  case JArr(items: Vector[Json])
  case JObj(fields: Vector[(String, Json)])

  def field(name: String): Option[Json] = this match
    case JObj(fields) => fields.collectFirst { case (k, v) if k == name => v }
    case _            => None

private[quintconnect4s] object Json:
  private final class ParseError(message: String) extends Exception(message)

  def parse(input: String): Either[String, Json] =
    val parser = new Parser(input)
    try
      val value = parser.value()
      parser.skipWs()
      if parser.pos == input.length then Right(value)
      else Left(s"unexpected trailing input at offset ${parser.pos}")
    catch case e: ParseError => Left(e.getMessage)

  private final class Parser(input: String):
    var pos = 0

    private def fail(message: String): Nothing =
      throw new ParseError(s"$message (at offset $pos)")

    def skipWs(): Unit =
      var go = true
      while go do
        if pos < input.length then
          input.charAt(pos) match
            case ' ' | '\n' | '\r' | '\t' => pos += 1
            case _                        => go = false
        else go = false

    def value(): Json =
      skipWs()
      if pos >= input.length then fail("unexpected end of input")
      input.charAt(pos) match
        case '{'                        => obj()
        case '['                        => arr()
        case '"'                        => Json.JStr(str())
        case 't'                        => literal("true", Json.JBool(true))
        case 'f'                        => literal("false", Json.JBool(false))
        case 'n'                        => literal("null", Json.JNull)
        case c if c == '-' || c.isDigit => num()
        case c                          => fail(s"unexpected character '$c'")

    private def literal(word: String, value: Json): Json =
      if input.regionMatches(pos, word, 0, word.length) then
        pos += word.length
        value
      else fail(s"expected '$word'")

    private def obj(): Json =
      pos += 1
      val fields = Vector.newBuilder[(String, Json)]
      skipWs()
      if pos < input.length && input.charAt(pos) == '}' then pos += 1
      else
        var done = false
        while !done do
          skipWs()
          if pos >= input.length || input.charAt(pos) != '"' then fail("expected object key")
          val key = str()
          skipWs()
          if pos >= input.length || input.charAt(pos) != ':' then fail("expected ':'")
          pos += 1
          fields += ((key, value()))
          skipWs()
          if pos < input.length && input.charAt(pos) == ',' then pos += 1
          else if pos < input.length && input.charAt(pos) == '}' then
            pos += 1
            done = true
          else fail("expected ',' or '}'")
      Json.JObj(fields.result())

    private def arr(): Json =
      pos += 1
      val items = Vector.newBuilder[Json]
      skipWs()
      if pos < input.length && input.charAt(pos) == ']' then pos += 1
      else
        var done = false
        while !done do
          items += value()
          skipWs()
          if pos < input.length && input.charAt(pos) == ',' then pos += 1
          else if pos < input.length && input.charAt(pos) == ']' then
            pos += 1
            done = true
          else fail("expected ',' or ']'")
      Json.JArr(items.result())

    private def num(): Json =
      val start = pos
      if pos < input.length && input.charAt(pos) == '-' then pos += 1
      while pos < input.length && input.charAt(pos).isDigit do pos += 1
      if pos < input.length && input.charAt(pos) == '.' then
        pos += 1
        while pos < input.length && input.charAt(pos).isDigit do pos += 1
      if pos < input.length && (input.charAt(pos) == 'e' || input.charAt(pos) == 'E') then
        pos += 1
        if pos < input.length && (input.charAt(pos) == '+' || input.charAt(pos) == '-') then pos += 1
        while pos < input.length && input.charAt(pos).isDigit do pos += 1
      Json.JNum(input.substring(start, pos))

    private def isHexDigit(c: Char): Boolean =
      (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')

    private def str(): String =
      pos += 1
      val sb = new java.lang.StringBuilder
      var done = false
      while !done do
        if pos >= input.length then fail("unterminated string")
        val c = input.charAt(pos)
        if c == '"' then
          pos += 1
          done = true
        else if c == '\\' then
          pos += 1
          if pos >= input.length then fail("unterminated escape sequence")
          input.charAt(pos) match
            case '"'  => sb.append('"'); pos += 1
            case '\\' => sb.append('\\'); pos += 1
            case '/'  => sb.append('/'); pos += 1
            case 'b'  => sb.append('\b'); pos += 1
            case 'f'  => sb.append('\f'); pos += 1
            case 'n'  => sb.append('\n'); pos += 1
            case 'r'  => sb.append('\r'); pos += 1
            case 't'  => sb.append('\t'); pos += 1
            case 'u' =>
              if pos + 4 >= input.length then fail("invalid unicode escape")
              val hex = input.substring(pos + 1, pos + 5)
              if !hex.forall(isHexDigit) then fail(s"invalid unicode escape '\\u$hex'")
              sb.append(Integer.parseInt(hex, 16).toChar)
              pos += 5
            case other => fail(s"invalid escape '\\$other'")
        else
          sb.append(c)
          pos += 1
      sb.toString

/** A value in the shape Quint emits into ITF traces. */
enum ItfValue:
  case Bool(value: Boolean)
  case Num(value: BigInt)
  case Str(value: String)
  case Tuple(items: List[ItfValue])
  case ListV(items: List[ItfValue])
  case SetV(items: Set[ItfValue])
  case MapV(entries: List[(ItfValue, ItfValue)])
  case Rec(fields: Map[String, ItfValue])

  def render: String = this match
    case Bool(b)       => b.toString
    case Num(n)        => n.toString
    case Str(s)        => "\"" + s + "\""
    case Tuple(items)  => items.map(_.render).mkString("(", ", ", ")")
    case ListV(items)  => items.map(_.render).mkString("List(", ", ", ")")
    case SetV(items)   => items.map(_.render).mkString("Set(", ", ", ")")
    case MapV(entries) => entries.map((k, v) => s"${k.render} -> ${v.render}").mkString("Map(", ", ", ")")
    case Rec(fields) =>
      fields.toList
        .sortBy(_._1)
        .map((k, v) => s"$k: ${v.render}")
        .mkString("{ ", ", ", " }")

  def asRec: Map[String, ItfValue] = this match
    case Rec(fields) => fields
    case _           => Map.empty

  def asStr: Option[String] = this match
    case Str(s) => Some(s)
    case _      => None

  /** Unwraps Quint's `Some(x)` / `None` encoding.
    *
    * `Right(Some(x))` is a plain value, `Right(None)` is an absent value, and `Left` means a
    * malformed `Some` (a `Some` without a `value`), which must not be silently read as absent.
    */
  def unwrapOption: Either[DecodeError, Option[ItfValue]] = this match
    case Rec(fields) if fields.get("tag").flatMap(_.asStr).contains("Some") =>
      fields.get("value").toRight(DecodeError("", "`Some` without a `value` field")).map(Some(_))
    case Rec(fields) if fields.get("tag").flatMap(_.asStr).contains("None") =>
      fields.get("value") match
        case None                                   => Right(None)
        case Some(payload) if ItfValue.isEmptyPayload(payload) => Right(None)
        case Some(other) =>
          Left(DecodeError("value", s"expected an empty payload in `None`, got ${other.render}"))
    case other => Right(Some(other))

object ItfValue:
  /** Whether this is one of the empty payload forms Quint emits for a nullary value. */
  def isEmptyPayload(value: ItfValue): Boolean = value match
    case ItfValue.Tuple(Nil)  => true
    case ItfValue.Rec(fields) => fields.isEmpty
    case _                    => false

  def fromJson(json: Json): Either[DecodeError, ItfValue] = json match
    case Json.JNull     => Left(DecodeError("", "null is not a valid ITF value"))
    case Json.JBool(b)  => Right(ItfValue.Bool(b))
    case Json.JStr(s)   => Right(ItfValue.Str(s))
    case Json.JNum(raw) =>
      if raw.contains('.') || raw.contains('e') || raw.contains('E') then
        Left(DecodeError("", s"Quint has no floats, got $raw"))
      else integer(raw)
    case Json.JObj(fields) => fromObject(fields)
    case Json.JArr(items)  => sequence(items.map(fromJson)).map(items => ItfValue.ListV(items.toList))

  private def fromObject(fields: Vector[(String, Json)]): Either[DecodeError, ItfValue] =
    fields match
      case Vector(("#bigint", Json.JStr(raw))) => integer(raw)
      case Vector(("#bigint", Json.JNum(raw))) => integer(raw)
      case Vector(("#tup", Json.JArr(items)))  =>
        sequence(items.map(fromJson)).map(items => ItfValue.Tuple(items.toList))
      case Vector(("#set", Json.JArr(items))) =>
        sequence(items.map(fromJson)).map(items => ItfValue.SetV(items.toSet))
      case Vector(("#map", Json.JArr(entries))) =>
        sequence(entries.map {
          case Json.JArr(Vector(k, v)) =>
            for
              key   <- fromJson(k)
              value <- fromJson(v)
            yield (key, value)
          case other => Left(DecodeError("", s"invalid map entry: $other"))
        }).map(entries => ItfValue.MapV(entries.toList))
      case _ =>
        val known = fields.filterNot((k, _) => k.startsWith("#"))
        sequence(known.map((k, v) => fromJson(v).map(v => (k, v)))).map(fields => ItfValue.Rec(fields.toMap))

  private def integer(raw: String): Either[DecodeError, ItfValue] =
    try Right(ItfValue.Num(BigInt(raw)))
    catch case _: NumberFormatException => Left(DecodeError("", s"expected a decimal integer, got $raw"))

  private def sequence[A](values: Vector[Either[DecodeError, A]]): Either[DecodeError, Vector[A]] =
    values.foldLeft[Either[DecodeError, Vector[A]]](Right(Vector.empty)) { (acc, next) =>
      for
        done  <- acc
        value <- next
      yield done :+ value
    }

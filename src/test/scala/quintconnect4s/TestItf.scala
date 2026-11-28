package quintconnect4s

object TestItf:
  def apply(json: String): ItfValue =
    Json.parse(json) match
      case Left(error) => throw new AssertionError(s"invalid test JSON: $error")
      case Right(parsed) =>
        ItfValue.fromJson(parsed) match
          case Right(value) => value
          case Left(error)  => throw new AssertionError(s"invalid test ITF: $error")

  def num(n: Int): ItfValue = ItfValue.Num(BigInt(n))

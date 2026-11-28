package quintconnect4s

/** Signals that model-based testing could not be carried out, or that it found a divergence. */
final class MbtFailure(message: String, cause: Throwable = null) extends RuntimeException(message, cause)

/** Narrows down where the checked state and the nondeterministic picks live in the trace.
  *
  * An empty `nondet` path means that Quint's built-in `mbt::actionTaken` / `mbt::nondetPicks`
  * variables are used. An empty `state` path means the state is at the top level of the trace.
  */
final case class Config(state: List[String] = Nil, nondet: List[String] = Nil)

final class Picks(val entries: Map[String, ItfValue]):
  def names: Set[String] = entries.keySet

  def raw(name: String): Option[ItfValue] = entries.get(name)

  /** Reads a pick that must decode; throws [[MbtFailure]] when it is absent or undecodable. */
  def get[A](name: String)(using decoder: Decoder[A]): A =
    entries.get(name) match
      case None =>
        throw new MbtFailure(
          s"Unknown nondet pick `$name`. Available picks: ${if entries.isEmpty then "<none>" else entries.keys.toList.sorted.mkString(", ")}"
        )
      case Some(value) =>
        decoder.decode(value) match
          case Right(decoded) => decoded
          case Left(error) =>
            throw new MbtFailure(s"Failed to decode nondet pick `$name`: $error")

  /** Reads a pick that may be absent: `None` means the trace recorded no choice (a Quint `None`),
    * while a pick that is present but does not decode to `A` throws [[MbtFailure]].
    */
  def opt[A](name: String)(using decoder: Decoder[A]): Option[A] =
    entries.get(name).flatMap { value =>
      decoder.decode(value) match
        case Right(decoded) => Some(decoded)
        case Left(error)    => throw new MbtFailure(s"Failed to decode nondet pick `$name`: $error")
    }

  override def toString: String =
    if entries.isEmpty then "<none>"
    else entries.toList.sortBy(_._1).map((name, value) => s"+ $name: ${value.render}").mkString("\n")

private object Picks:
  /** A malformed `Some` (one without a `value`) is an error rather than an absent pick. */
  def fromRecord(record: Map[String, ItfValue]): Picks =
    val picks = record.flatMap { (name, value) =>
      value.unwrapOption match
        case Right(Some(unwrapped)) => Some((name, unwrapped))
        case Right(None)            => None
        case Left(error)            => throw new MbtFailure(s"Malformed nondet pick `$name`: $error")
    }
    new Picks(picks)

  val empty: Picks = new Picks(Map.empty)

final class Step(val actionTaken: String, val picks: Picks, val state: ItfValue):
  def param[A](name: String)(using decoder: Decoder[A]): A = picks.get(name)

  def opt[A](name: String)(using decoder: Decoder[A]): Option[A] = picks.opt(name)

  /** Decodes this step into a variant of the action ADT `A`, selected by [[actionTaken]]; throws
    * [[MbtFailure]] when the action is not declared by the ADT.
    */
  def dispatch[A](using decoder: Decoder[A]): A =
    decoder.decodeVariant(actionTaken, ItfValue.Rec(picks.entries)) match
      case Right(action) => action
      case Left(error)   => throw new MbtFailure(s"Failed to decode action `$actionTaken`: $error")

  /** An exception for drivers to throw from an unhandled action. */
  def unknownAction: MbtFailure =
    new MbtFailure(
      s"Unimplemented action `$actionTaken` (nondet picks: ${if picks.entries.isEmpty then "<none>" else picks.entries.keys.toList.sorted.mkString(", ")})"
    )

  override def toString: String =
    s"""Action taken: $actionTaken
       |Nondet picks:
       |${picks}
       |Next state: ${state.render}""".stripMargin

object Step:
  def fromState(state: ItfValue, config: Config): Step =
    val record = state match
      case ItfValue.Rec(fields) => fields
      case other                => throw new MbtFailure(s"Expected the trace state to be a record, got ${other.render}")

    if config.nondet.isEmpty then
      val action = record
        .getOrElse("mbt::actionTaken", throw new MbtFailure("Missing `mbt::actionTaken` in the trace state"))
        .asStr
        .getOrElse(throw new MbtFailure("`mbt::actionTaken` must be a string"))
      val picks = record
        .getOrElse("mbt::nondetPicks", throw new MbtFailure("Missing `mbt::nondetPicks` in the trace state"))
        .asRec
      val withoutMbt = ItfValue.Rec(record - "mbt::actionTaken" - "mbt::nondetPicks")
      new Step(action, Picks.fromRecord(picks), valueAt(withoutMbt, config.state))
    else
      val sumType = recordAt(record, config.nondet)
      val action = sumType
        .get("tag")
        .flatMap(_.asStr)
        .getOrElse(throw new MbtFailure(s"Expected a sum type variant at `${config.nondet.mkString(".")}`"))
      val picks = sumType.get("value") match
        case Some(ItfValue.Tuple(Nil)) | None => Picks.empty
        case Some(ItfValue.Rec(fields))       => Picks.fromRecord(fields)
        case Some(other) =>
          throw new MbtFailure(
            s"Expected the variant payload at `${config.nondet.mkString(".")}` to be a record, got ${other.render}"
          )
      val withoutMbt = ItfValue.Rec(record - "mbt::actionTaken" - "mbt::nondetPicks")
      new Step(action, picks, valueAt(withoutMbt, config.state))

  private def valueAt(state: ItfValue, path: List[String]): ItfValue =
    path.foldLeft(state) { (current, segment) =>
      current.asRec.get(segment) match
        case Some(next) => next
        case None =>
          throw new MbtFailure(s"Can not find a value at `$segment` in path ${path.mkString(".")}: ${current.render}")
    }

  private def recordAt(state: Map[String, ItfValue], path: List[String]): Map[String, ItfValue] =
    path.foldLeft(state) { (current, segment) =>
      current.get(segment) match
        case Some(ItfValue.Rec(next)) => next
        case Some(other) =>
          throw new MbtFailure(s"`$segment` is not a record in path ${path.mkString(".")}: ${other.render}")
        case None => throw new MbtFailure(s"Can not find a record at `$segment` in path ${path.mkString(".")}")
    }

trait Driver[S]:
  /** The implementation state in the vocabulary of the specification, ghost variables included. */
  def state: S

  def step(step: Step): Unit

  def config: Config = Config()

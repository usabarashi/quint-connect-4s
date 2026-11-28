package quintconnect4s

import scala.annotation.unused
import scala.compiletime.{constValueTuple, erasedValue, summonFrom, summonInline}
import scala.deriving.Mirror

/** Type class that decodes an [[ItfValue]] into a Scala value.
  *
  * Mirrors what `serde::Deserialize` does for quint-connect: instances for primitives, options,
  * collections and tuples are provided by [[Decoder]]'s companion, and instances for case classes
  * and enums are derived with `derives Decoder`.
  */
trait Decoder[A]:
  def decode(value: ItfValue): Either[DecodeError, A]

  /** Decodes the payload carried by a sum type variant (the contents of its `value` field). */
  def decodePayload(value: ItfValue): Either[DecodeError, A] = decode(value)

  def decodeVariant(name: String, @unused payload: ItfValue): Either[DecodeError, A] =
    Left(DecodeError("", s"`$name` is not a variant of this sum type"))

  def variantNames: List[String] = Nil

  /** Value used when a record field / pick is absent. Only `Option` decoders provide one. */
  def absentValue: Option[A] = None

object Decoder:
  given Decoder[ItfValue] with
    def decode(value: ItfValue): Either[DecodeError, ItfValue] = Right(value)

  given Decoder[Unit] with
    def decode(value: ItfValue): Either[DecodeError, Unit] = Right(())

  given Decoder[Boolean] with
    def decode(value: ItfValue): Either[DecodeError, Boolean] = value match
      case ItfValue.Bool(b) => Right(b)
      case other            => Left(DecodeError("", s"expected a boolean, got ${other.render}"))

  given Decoder[String] with
    def decode(value: ItfValue): Either[DecodeError, String] = value match
      case ItfValue.Str(s) => Right(s)
      case other           => Left(DecodeError("", s"expected a string, got ${other.render}"))

  given Decoder[BigInt] with
    def decode(value: ItfValue): Either[DecodeError, BigInt] = value match
      case ItfValue.Num(n) => Right(n)
      case other           => Left(DecodeError("", s"expected a number, got ${other.render}"))

  given Decoder[Long] = numeric("Long", n => if n.isValidLong then Some(n.toLong) else None)
  given Decoder[Int]  = numeric("Int", n => if n.isValidInt then Some(n.toInt) else None)

  private def numeric[A](name: String, convert: BigInt => Option[A]): Decoder[A] =
    new Decoder[A]:
      def decode(value: ItfValue): Either[DecodeError, A] = value match
        case ItfValue.Num(n) => convert(n).toRight(DecodeError("", s"$n does not fit in $name"))
        case other           => Left(DecodeError("", s"expected a number, got ${other.render}"))

  given [A](using element: Decoder[A]): Decoder[List[A]] = sequenceLike[A]

  given [A](using element: Decoder[A]): Decoder[Vector[A]] = new Decoder[Vector[A]]:
    private val underlying = sequenceLike[A]

    def decode(value: ItfValue): Either[DecodeError, Vector[A]] = underlying.decode(value).map(_.toVector)

  given [A](using element: Decoder[A]): Decoder[Set[A]] = new Decoder[Set[A]]:
    def decode(value: ItfValue): Either[DecodeError, Set[A]] = value match
      case ItfValue.SetV(items)  => decodeAll(items.toList).map(_.toSet)
      case ItfValue.ListV(items) => decodeAll(items).map(_.toSet)
      case other                 => Left(DecodeError("", s"expected a set, got ${other.render}"))

    private def decodeAll(items: List[ItfValue]): Either[DecodeError, List[A]] =
      items.foldLeft[Either[DecodeError, List[A]]](Right(Nil)) { (acc, item) =>
        for
          done  <- acc
          value <- element.decode(item)
        yield value :: done
      }

  given [K, V](using key: Decoder[K], value: Decoder[V]): Decoder[Map[K, V]] = new Decoder[Map[K, V]]:
    def decode(input: ItfValue): Either[DecodeError, Map[K, V]] = input match
      case ItfValue.MapV(entries) =>
        entries.foldLeft[Either[DecodeError, Map[K, V]]](Right(Map.empty)) { (acc, entry) =>
          val (rawKey, rawValue) = entry
          for
            done  <- acc
            k     <- key.decode(rawKey)
            v     <- value.decode(rawValue)
          yield done.updated(k, v)
        }
      case other => Left(DecodeError("", s"expected a map, got ${other.render}"))

  given [A, B](using first: Decoder[A], second: Decoder[B]): Decoder[(A, B)] =
    new Decoder[(A, B)]:
      def decode(value: ItfValue): Either[DecodeError, (A, B)] = value match
        case ItfValue.Tuple(List(x, y)) =>
          for
            a <- first.decode(x)
            b <- second.decode(y)
          yield (a, b)
        case other => Left(DecodeError("", s"expected a 2-tuple, got ${other.render}"))

  given [A, B, C](using first: Decoder[A], second: Decoder[B], third: Decoder[C]): Decoder[(A, B, C)] =
    new Decoder[(A, B, C)]:
      def decode(value: ItfValue): Either[DecodeError, (A, B, C)] = value match
        case ItfValue.Tuple(List(x, y, z)) =>
          for
            a <- first.decode(x)
            b <- second.decode(y)
            c <- third.decode(z)
          yield (a, b, c)
        case other => Left(DecodeError("", s"expected a 3-tuple, got ${other.render}"))

  /** Quint models optional values as the sum type `Some(a) | None`. */
  given [A](using element: Decoder[A]): Decoder[Option[A]] = new Decoder[Option[A]]:
    def decode(value: ItfValue): Either[DecodeError, Option[A]] = value match
      case ItfValue.Rec(fields) if fields.get("tag").flatMap(_.asStr).contains("Some") =>
        fields.get("value") match
          case Some(payload) => element.decode(payload).map(Some(_))
          case None          => Left(DecodeError("value", "missing `value` in `Some`"))
      case ItfValue.Rec(fields) if fields.get("tag").flatMap(_.asStr).contains("None") =>
        fields.get("value") match
          case None                                                    => Right(None)
          case Some(payload) if ItfValue.isEmptyPayload(payload)        => Right(None)
          case Some(other) =>
            Left(DecodeError("value", s"expected an empty payload in `None`, got ${other.render}"))
      case other =>
        Left(DecodeError("", s"expected Some(_) or None, got ${other.render}"))

    override def absentValue: Option[Option[A]] = Some(None)

  private def sequenceLike[A](using element: Decoder[A]): Decoder[List[A]] =
    new Decoder[List[A]]:
      def decode(value: ItfValue): Either[DecodeError, List[A]] = value match
        case ItfValue.ListV(items) => decodeAll(items)
        case ItfValue.SetV(items)  => decodeAll(items.toList)
        case other                 => Left(DecodeError("", s"expected a list, got ${other.render}"))

      private def decodeAll(items: List[ItfValue]): Either[DecodeError, List[A]] =
        items.foldLeft[Either[DecodeError, List[A]]](Right(Nil)) { (acc, item) =>
          for
            done  <- acc
            value <- element.decode(item)
          yield done :+ value
        }

  inline def derived[A](using m: Mirror.Of[A]): Decoder[A] =
    inline m match
      case s: Mirror.SumOf[A]     => derivedSum[A](s)
      case p: Mirror.ProductOf[A] => derivedProduct[A](p)

  inline def derivedProduct[A](p: Mirror.ProductOf[A]): Decoder[A] =
    val labels = labelsOf[p.MirroredElemLabels]
    val fields = summonDecoders[p.MirroredElemTypes].toList.asInstanceOf[List[Decoder[Any]]]
    new ProductDecoder[A]((product: Product) => p.fromProduct(product), labels, fields)

  inline def derivedSum[A](s: Mirror.SumOf[A]): Decoder[A] =
    val labels   = labelsOf[s.MirroredElemLabels]
    val variants = summonChildren[s.MirroredElemTypes].toList.asInstanceOf[List[Decoder[Any]]]
    new SumDecoder[A](labels, variants)

  private inline def labelsOf[Labels <: Tuple]: List[String] =
    constValueTuple[Labels].productIterator.map(_.toString).toList

  private inline def summonDecoders[Types <: Tuple]: Tuple =
    inline erasedValue[Types] match
      case _: EmptyTuple => EmptyTuple
      case _: (t *: ts)  => summonInline[Decoder[t]] *: summonDecoders[ts]

  private inline def summonChildren[Types <: Tuple]: Tuple =
    inline erasedValue[Types] match
      case _: EmptyTuple => EmptyTuple
      case _: (t *: ts)  => summonChild[t] *: summonChildren[ts]

  /** Explicit decoders win over derivation, so a child can customise its own decoding. */
  private inline def summonChild[T]: Decoder[T] =
    summonFrom {
      case decoder: Decoder[T]    => decoder
      case p: Mirror.ProductOf[T] => derivedProduct[T](p)
    }

private final class ArrayProduct(values: Array[Any]) extends Product:
  def canEqual(that: Any): Boolean  = false
  def productArity: Int             = values.length
  def productElement(n: Int): Any   = values(n)

private final class ProductDecoder[A](
    fromProduct: Product => A,
    labels: List[String],
    fieldDecoders: List[Decoder[Any]]
) extends Decoder[A]:
  private val size = labels.length

  def decode(value: ItfValue): Either[DecodeError, A] = value match
    case ItfValue.Rec(fields) => fromRecord(fields)
    case other                => Left(DecodeError("", s"expected a record, got ${other.render}"))

  private def fromRecord(fields: Map[String, ItfValue]): Either[DecodeError, A] =
    val values             = new Array[Any](size)
    var error: DecodeError = null
    var i                  = 0
    while error == null && i < size do
      val label   = labels(i)
      val decoder = fieldDecoders(i)
      fields.get(label) match
        case Some(field) =>
          decoder.decode(field) match
            case Right(value) => values(i) = value
            case Left(err)    => error = err.prepend(label)
        case None =>
          decoder.absentValue match
            case Some(value) => values(i) = value
            case None        => error = DecodeError(label, "missing field")
      i += 1
    if error != null then Left(error) else Right(fromProduct(new ArrayProduct(values)))

  override def decodePayload(value: ItfValue): Either[DecodeError, A] =
    if size == 0 then
      if ItfValue.isEmptyPayload(value) then Right(fromProduct(EmptyTuple))
      else Left(DecodeError("", s"expected an empty payload, got ${value.render}"))
    else if size == 1 then
      val decoder = fieldDecoders.head
      val decoded = decoder.decode(value).orElse {
        value match
          case ItfValue.Tuple(items) if items.length == 1 => decoder.decode(items.head)
          case other => Left(DecodeError("", s"expected a single payload, got ${other.render}"))
      }
      decoded.map(field => fromProduct(new ArrayProduct(Array(field))))
    else
      value match
        case ItfValue.Tuple(items) if items.length == size => fromElements(items.toArray)
        case ItfValue.Tuple(items) =>
          Left(DecodeError("", s"expected $size payload values, got ${items.length}"))
        case ItfValue.Rec(_) => decode(value)
        case other           => Left(DecodeError("", s"expected $size payload values, got ${other.render}"))

  private def fromElements(values: Array[ItfValue]): Either[DecodeError, A] =
    val decoded            = new Array[Any](size)
    var error: DecodeError = null
    var i                  = 0
    while error == null && i < size do
      fieldDecoders(i).decode(values(i)) match
        case Right(value) => decoded(i) = value
        case Left(err)    => error = err.prepend(labels(i))
      i += 1
    if error != null then Left(error) else Right(fromProduct(new ArrayProduct(decoded)))

private final class SumDecoder[A](labels: List[String], variants: List[Decoder[Any]]) extends Decoder[A]:
  private val byName: Map[String, Decoder[Any]] = labels.zip(variants).toMap

  def decode(value: ItfValue): Either[DecodeError, A] = value match
    case ItfValue.Rec(fields) =>
      fields.get("tag").flatMap(_.asStr) match
        case Some(tag) =>
          byName.get(tag) match
            case Some(decoder) =>
              decoder.decodePayload(fields.getOrElse("value", ItfValue.Tuple(Nil))).map(_.asInstanceOf[A])
            case None =>
              Left(DecodeError("", s"unknown variant `$tag`, expected one of: ${labels.mkString(", ")}"))
        case None =>
          Left(DecodeError("", s"expected a sum type value with a string `tag`, got ${value.render}"))
    case other => Left(DecodeError("", s"expected a sum type value, got ${other.render}"))

  override def decodeVariant(name: String, payload: ItfValue): Either[DecodeError, A] =
    byName.get(name) match
      case Some(decoder) => decoder.decodePayload(payload).map(_.asInstanceOf[A])
      case None =>
        Left(DecodeError("", s"`$name` does not match any variant (expected one of: ${labels.mkString(", ")})"))

  override def variantNames: List[String] = labels

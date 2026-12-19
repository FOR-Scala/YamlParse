package cua.li.ti.yaml.format

import cua.li.ti.yaml.model.*

import scala.collection.mutable
import scala.compiletime.{constValueTuple, erasedValue, error, summonAll, summonFrom, summonInline}
import scala.deriving.Mirror
import scala.util.{Failure, NotGiven, Success, Try}

/** Inline `Mirror`-based derivation of formats for products, tuples and sums.
  */
trait YamlDerivation:

  /** Whether `None` members are rendered as `null` instead of being omitted. */
  protected def includeNullFields: Boolean = false

  /** Field naming and strictness of the derived product formats. */
  protected def derivationConfig: DerivationConfig = DerivationConfig.default

  /** Derives a format for a product (case class), tuple or sum type. */
  inline given derived[A](using m: Mirror.Of[A], ng: NotGiven[A <:< YamlNode]): YamlFormat[A] =
    inline m match
      case p: Mirror.ProductOf[A] =>
        summonFrom:
          case _: (A <:< Tuple) => tupleFormat[A](p)
          case _                => productFormat[A](p, includeNullFields)
      case s: Mirror.SumOf[A] =>
        sumFormat[A](s)

  /** Builds a format for a product type from its element formats. */
  inline def productFormat[A](p: Mirror.ProductOf[A], includeNulls: Boolean): YamlFormat[A] =
    ProductYamlFormat(
      p,
      constValueTuple[p.MirroredElemLabels].productIterator.map(_.toString).toList,
      summonAll[Tuple.Map[p.MirroredElemTypes, YamlFormat]].productIterator.toList.asInstanceOf[List[YamlFormat[?]]],
      defaultValues[p.MirroredElemTypes],
      includeNulls,
      derivationConfig
    )

  /** The `DefaultValue` of each element type, when one exists. */
  inline def defaultValues[T <: Tuple]: List[Option[Any]] =
    inline erasedValue[T] match
      case _: EmptyTuple => Nil
      case _: (t *: ts)  =>
        summonFrom:
          case d: DefaultValue[t] => Some(d.default) :: defaultValues[ts]
          case _                  => None :: defaultValues[ts]

  /** Builds a format for a tuple type (as a YAML sequence). */
  inline def tupleFormat[A](p: Mirror.ProductOf[A]): YamlFormat[A] =
    TupleYamlFormat(
      p,
      summonAll[Tuple.Map[p.MirroredElemTypes, YamlFormat]].productIterator.toList.asInstanceOf[List[YamlFormat[?]]]
    )

  /** Builds a format for a sum type (sealed trait / enum).
    *
    * Nested mode: a product alternative is a single-entry mapping `{AlternativeName: body}`; a singleton alternative
    * (case object / enum singleton) is the bare name.
    */
  inline def sumFormat[A](s: Mirror.SumOf[A]): YamlFormat[A] =
    SumYamlFormat(
      s,
      constValueTuple[s.MirroredElemLabels].productIterator.map(_.toString).toList,
      sumAlternatives[s.MirroredElemTypes]
    )

  /** One format per sum alternative, in declaration order. */
  inline def sumAlternatives[T <: Tuple]: List[SumAlternative] =
    inline erasedValue[T] match
      case _: EmptyTuple => Nil
      case _: (t *: ts)  =>
        SumAlternative(summonInline[YamlFormat[t]].asInstanceOf[YamlFormat[Any]]) :: sumAlternatives[ts]

/** Supplies an alternative rendering mode for optional case class members: `None` values are rendered as `null` instead
  * of being omitted.
  */
trait NullOptions extends YamlDerivation:
  override protected def includeNullFields: Boolean = true

/** One alternative of a sum type, encoded by its format. */
private[format] final case class SumAlternative(format: YamlFormat[Any]):
  def write(value: Any): YamlNode = format.write(value)
  def read(body: YamlNode): Try[Any] = format.read(body)

/** Nested-mode sum format: `{Name: body}` for products, `Name` for singletons. */
private[format] final class SumYamlFormat[A](
    s: Mirror.SumOf[A],
    labels: List[String],
    alternatives: List[SumAlternative]
) extends YamlFormat[A]:

  /** Index of an alternative by label. */
  private def indexOf(name: String): Option[Int] =
    val i = labels.indexOf(name)
    if i < 0 then None else Some(i)

  /** §10.3: a sum alternative as a nested single-entry mapping; an alternative without a body (case object / enum
    * singleton) is the bare name.
    */
  def write(a: A): YamlNode =
    val ordinal = s.ordinal(a)
    val label = labels(ordinal)
    // write once: an empty mapping body means a bodyless alternative
    alternatives(ordinal).write(a) match
      case m: YamlMapNode if m.pairs.isEmpty => YamlStr(label)
      case body                              => YamlMap(mutable.LinkedHashMap(YamlStr(label) -> body))

  /** §10.3: reads a sum alternative from its name or nested mapping. */
  def read(node: YamlNode): Try[A] = node match
    case YamlStr(name) =>
      indexOf(name) match
        case Some(i) =>
          // a bodyless alternative reads from the empty mapping it writes
          alternatives(i).read(YamlMap(mutable.LinkedHashMap.empty)).map(_.asInstanceOf[A])
        case None => DeserializationFailure(s"unknown alternative: $name")
    case m: YamlMapNode if m.pairs.size == 1 =>
      m.pairs.head match
        case (YamlStr(name), body) =>
          indexOf(name) match
            case Some(i) => alternatives(i).read(body).map(_.asInstanceOf[A])
            case None    => DeserializationFailure(s"unknown alternative: $name")
        case (other, _) => DeserializationFailure(s"expected an alternative name, but got $other")
    case other =>
      DeserializationFailure(s"expected an alternative name or a single-entry mapping, but got $other")

/** Helpers shared by the derived formats. */
private[format] object YamlDerivationSupport:
  /** Sequences `Try`s, failing on the first error. */
  def sequence[T](tries: Seq[Try[T]]): Try[Seq[T]] =
    tries.foldLeft[Try[Seq[T]]](Success(Seq.empty)): (acc, cur) =>
      for done <- acc; next <- cur yield done :+ next

private[format] final class ProductYamlFormat[A](
    p: Mirror.ProductOf[A],
    labels: List[String],
    formats: List[YamlFormat[?]],
    defaults: List[Option[Any]],
    includeNulls: Boolean,
    config: DerivationConfig
) extends YamlFormat[A]:

  /** The YAML key of a field. */
  private def keyOf(label: String): String = config.fieldNaming(label)

  /** Prefixes a read failure with the field name. */
  private def atField(label: String, t: Try[Any]): Try[Any] =
    t match
      case Failure(e: DeserializationException) => Failure(e.copy(fieldNames = label :: e.fieldNames))
      case other                                => other

  /** §10.3: renders a case class as a `!!map` of field name to value. */
  def write(a: A): YamlNode =
    val values = a.asInstanceOf[Product].productIterator.toList
    val fields = labels
      .zip(values)
      .zip(formats)
      .flatMap:
        case ((label, value), format) =>
          if !includeNulls && value == None then None
          else Some(YamlStr(keyOf(label)) -> format.asInstanceOf[YamlFormat[Any]].write(value))
    YamlMap(mutable.LinkedHashMap(fields*))

  /** §10.3: reads a case class from a mapping, using `DefaultValue` for missing fields and rejecting unknown keys when
    * configured.
    */
  def read(node: YamlNode): Try[A] = node match
    case m: YamlMapNode =>
      val keys = labels.map(keyOf)
      val unknown = if config.strictUnknownKeys then
        m.pairs.keys.collect { case YamlStr(k) if !keys.contains(k) => k }.toList
      else Nil
      if unknown.nonEmpty then DeserializationFailure(s"unknown fields: ${unknown.mkString(", ")}")
      else
        val reads = labels
          .zip(formats)
          .zip(defaults)
          .map:
            case ((label, format), default) =>
              m.key(YamlStr(keyOf(label))) match
                case Some(value) => atField(label, format.read(value))
                case None        =>
                  default match
                    case Some(d) => Success(d)
                    case None    => atField(label, format.read(YamlNull()))
        YamlDerivationSupport.sequence(reads).map(values => p.fromProduct(Tuple.fromArray(values.toArray)))
    case other => DeserializationFailure("YamlMap or YamlOrderedMap expected, but got " + other)

private[format] final class TupleYamlFormat[A](
    p: Mirror.ProductOf[A],
    formats: List[YamlFormat[?]]
) extends YamlFormat[A]:

  /** §10.3: renders a tuple as a `!!seq` of its elements. */
  def write(a: A): YamlNode =
    val values = a.asInstanceOf[Product].productIterator.toList
    YamlSeq(values.zip(formats).map { case (value, format) => format.asInstanceOf[YamlFormat[Any]].write(value) })

  /** §10.3: reads a tuple from a `!!seq` of the expected length. */
  def read(node: YamlNode): Try[A] = node match
    case YamlSeq(values) if values.length == formats.length =>
      YamlDerivationSupport
        .sequence(values.toList.zip(formats).map { case (value, format) => format.read(value) })
        .map(values => p.fromProduct(Tuple.fromArray(values.toArray)))
    case YamlSeq(values) =>
      DeserializationFailure(s"Expected ${formats.length} elements as Tuple, but got ${values.length}")
    case other => DeserializationFailure("Expected Tuple as YamlSeq, but got " + other)

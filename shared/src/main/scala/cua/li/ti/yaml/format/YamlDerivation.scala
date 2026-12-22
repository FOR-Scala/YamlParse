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

  /** Derives a format for a product (case class) with an explicit configuration, instead of the protocol's
    * [[derivationConfig]] (field naming, aliases, null policy).
    */
  inline def derivedWith[A](config: DerivationConfig)(using
      m: Mirror.ProductOf[A],
      ng: NotGiven[A <:< YamlNode]
  ): YamlFormat[A] =
    summonFrom:
      case _: (A <:< Tuple) => tupleFormat[A](m)
      case _                => productFormat[A](m, includeNullFields, config)

  /** Builds a format for a product type from its element formats. */
  inline def productFormat[A](p: Mirror.ProductOf[A], includeNulls: Boolean): YamlFormat[A] =
    productFormat[A](p, includeNulls, derivationConfig)

  /** Builds a format for a product type from its element formats, with an explicit configuration. */
  inline def productFormat[A](
      p: Mirror.ProductOf[A],
      includeNulls: Boolean,
      config: DerivationConfig
  ): YamlFormat[A] =
    ProductYamlFormat(
      p,
      constValueTuple[p.MirroredElemLabels].productIterator.map(_.toString).toList,
      summonAll[Tuple.Map[p.MirroredElemTypes, YamlFormat]].productIterator.toList.asInstanceOf[List[YamlFormat[?]]],
      defaultValues[p.MirroredElemTypes],
      includeNulls,
      config
    )

  /** The explicit `DefaultValue` of each element type, when one exists.
    *
    * `Option` elements are left out on purpose: their fallback (`None`) is the last tier and must not shadow a case
    * class parameter default such as `Option[Int] = Some(1)`; the field format applied to `null` already yields `None`.
    */
  inline def defaultValues[T <: Tuple]: List[Option[Any]] =
    inline erasedValue[T] match
      case _: EmptyTuple => Nil
      case _: (t *: ts)  =>
        inline erasedValue[t] match
          case _: Option[?] => None :: defaultValues[ts]
          case _            => summonInline[FieldDefault[t]].value :: defaultValues[ts]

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

  /** Levenshtein distance, used to suggest a known key for a typo. */
  def editDistance(a: String, b: String): Int =
    val previous = Array.tabulate(b.length + 1)(identity)
    val current = new Array[Int](b.length + 1)
    var i = 1
    while i <= a.length do
      current(0) = i
      var j = 1
      while j <= b.length do
        val substitution = previous(j - 1) + (if a(i - 1) == b(j - 1) then 0 else 1)
        current(j) = math.min(math.min(previous(j) + 1, current(j - 1) + 1), substitution)
        j += 1
      Array.copy(current, 0, previous, 0, current.length)
      i += 1
    previous(b.length)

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

  /** The keys accepted for each field: the canonical one first, then its aliases. */
  private val acceptedKeys: List[List[String]] =
    labels.map(label => keyOf(label) :: config.aliases.getOrElse(label, Nil))

  /** Every key an alias-aware read accepts. */
  private val knownKeys: Set[String] = acceptedKeys.flatten.toSet

  /** Default getters of the case class parameters (companion methods, looked up once). */
  private lazy val defaultGetters: List[Option[() => Option[Any]]] =
    MirrorDefaults.defaults(p, labels.length)

  /** The case class parameter default of a field, if it has one. */
  private def parameterDefault(index: Int): Option[Any] =
    defaultGetters(index).flatMap(getter => getter())

  /** Prefixes a read failure with the field name. */
  private def atField(label: String, t: Try[Any]): Try[Any] = FieldPath.atField(label)(t)

  /** The known key closest to a typo, when it is close enough to be a useful suggestion. */
  private def closestKey(key: String): Option[String] =
    knownKeys.toList
      .map(candidate => candidate -> YamlDerivationSupport.editDistance(key, candidate))
      .sortBy(_._2)
      .headOption
      .collect { case (candidate, distance) if distance <= math.max(2, key.length / 2) => candidate }

  /** Reads a present `null`: the null policy decides between a default and the field format. */
  private def readNull(label: String, format: YamlFormat[?], default: Option[Any], index: Int): Try[Any] =
    config.nullPolicy match
      case NullPolicy.Reject     => DeserializationFailure(s"null value is not allowed for field '$label'")
      case NullPolicy.UseDefault =>
        default.orElse(parameterDefault(index)) match
          case Some(value) => Success(value)
          case None        => atField(label, format.read(YamlNull()))
      case NullPolicy.KeepNull => atField(label, format.read(YamlNull()))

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

  /** §10.3: reads a case class from a mapping, using the explicit `DefaultValue`, the case class parameter default or
    * the field format for missing fields, and rejecting unknown keys when configured.
    *
    * An alias of a field is read like its canonical key; when several of them appear, the last one in document order
    * wins (the historical SnakeYAML behavior).
    */
  def read(node: YamlNode): Try[A] = node match
    case m: YamlMapNode =>
      val entries = m.pairs.iterator.collect { case (YamlStr(k), v) => (k, v) }.toVector
      val unknown =
        if config.strictUnknownKeys then entries.map(_._1).filterNot(knownKeys).distinct
        else Vector.empty
      if unknown.nonEmpty then
        val expected = knownKeys.toList.sorted
        val details = unknown.map: key =>
          closestKey(key) match
            case Some(suggestion) => s"$key (did you mean '$suggestion'?)"
            case None             => key
        DeserializationFailure(
          s"unknown fields: ${details.mkString(", ")}; expected one of: ${expected.mkString(", ")}"
        )
      else
        val reads = labels
          .zip(formats)
          .zip(defaults)
          .zipWithIndex
          .map:
            case (((label, format), default), index) =>
              val keys = acceptedKeys(index)
              entries.reverseIterator.collectFirst { case (key, value) if keys.contains(key) => value } match
                case Some(YamlNull()) => readNull(label, format, default, index)
                case Some(value)      => atField(label, format.read(value))
                case None             =>
                  default.orElse(parameterDefault(index)) match
                    case Some(value) => Success(value)
                    case None        => atField(label, format.read(YamlNull()))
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
        .sequence(
          values.toList
            .zip(formats)
            .zipWithIndex
            .map:
              case ((value, format), index) => FieldPath.atIndex(index)(format.read(value))
        )
        .map(values => p.fromProduct(Tuple.fromArray(values.toArray)))
    case YamlSeq(values) =>
      DeserializationFailure(s"Expected ${formats.length} elements as Tuple, but got ${values.length}")
    case other => DeserializationFailure("Expected Tuple as YamlSeq, but got " + other)

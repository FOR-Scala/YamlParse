package cua.li.ti.yaml.format

import cua.li.ti.yaml.model.*

import java.time.*
import java.util.Date

import scala.util.{Failure, Success, Try}

/** How the scalar formats coerce YAML scalars. */
enum ScalarPolicy:
  /** Follow the tag: only `!!str` reads as `String`, only `!!int` as an integer, and so on. */
  case Strict

  /** Also accept scalars as text: any scalar reads as `String`, and numeric text (`"5"`) reads as a number. */
  case Lenient

/** Provides the formats for the most important Scala types.
  */
trait BasicFormats:

  /** How scalars are coerced.
    *
    * Override it in a protocol instead of recomposing it:
    * {{{
    * object MeuProtocolo extends DefaultYamlProtocol:
    *   override protected def scalarPolicy: ScalarPolicy = ScalarPolicy.Lenient
    * }}}
    */
  protected def scalarPolicy: ScalarPolicy = ScalarPolicy.Strict

  /** The text of any scalar node, or `None` for collections. */
  private def scalarText(value: YamlNode): Option[String] = value match
    case YamlStr(s)               => Some(s)
    case YamlInt(i)               => Some(i.toString)
    case YamlFloat(Right(v))      => Some(v.toString)
    case YamlFloat(Left(special)) => Some(special.toString)
    case YamlBool(b)              => Some(b.toString)
    case YamlTimestamp(z)         => Some(z.toString)
    case YamlBinary(bytes)        => Some(new String(bytes, java.nio.charset.StandardCharsets.UTF_8))
    case YamlNull()               => Some("")
    case _                        => None

  /** Any scalar as text when the policy is lenient. */
  private def lenientText(value: YamlNode): Option[String] =
    if scalarPolicy == ScalarPolicy.Lenient then scalarText(value) else None

  /** String content of a scalar used where a number is expected, when the policy is lenient. */
  private def numericText(value: YamlNode): Option[String] = value match
    case YamlStr(s) if scalarPolicy == ScalarPolicy.Lenient => Some(s.trim)
    case _                                                  => None

  /** Converts a numeric text, keeping only successes. */
  private def numeric[A](text: String)(convert: String => A): Option[A] =
    try Some(convert(text))
    catch case _: NumberFormatException => None

  /** `Byte` as `!!int` (§10.3). */
  given byteFormat: YamlFormat[Byte] with
    def write(x: Byte): YamlNode = YamlInt(BigInt(x))
    def read(value: YamlNode) = value match
      case YamlInt(x) =>
        if x.isValidByte then Success(x.toByte)
        else DeserializationFailure("Literal is not valid Byte " + x)
      case x =>
        numericText(x).flatMap(text => numeric(text)(_.toByte)) match
          case Some(v) => Success(v)
          case None    => DeserializationFailure("Expected Byte as YamlInt, but got " + x)

  /** `Short` as `!!int` (§10.3). */
  given shortFormat: YamlFormat[Short] with
    def write(x: Short): YamlNode = YamlInt(BigInt(x))
    def read(value: YamlNode) = value match
      case YamlInt(x) =>
        if x.isValidShort then Success(x.toShort)
        else DeserializationFailure("Literal is not valid Short " + x)
      case x =>
        numericText(x).flatMap(text => numeric(text)(_.toShort)) match
          case Some(v) => Success(v)
          case None    => DeserializationFailure("Expected Short as YamlInt, but got " + x)

  /** `Int` as `!!int` (§10.3). */
  given intFormat: YamlFormat[Int] with
    def write(x: Int): YamlNode = YamlInt(BigInt(x))
    def read(value: YamlNode) = value match
      case YamlInt(x) =>
        if x.isValidInt then Success(x.toInt)
        else DeserializationFailure("Literal is not valid Int " + x)
      case x =>
        numericText(x).flatMap(text => numeric(text)(_.toInt)) match
          case Some(v) => Success(v)
          case None    => DeserializationFailure("Expected Int as YamlInt, but got " + x)

  /** `Long` as `!!int` (§10.3). */
  given longFormat: YamlFormat[Long] with
    def write(x: Long): YamlNode = YamlInt(BigInt(x))
    def read(value: YamlNode) = value match
      case YamlInt(x) =>
        if x.isValidLong then Success(x.toLong)
        else DeserializationFailure("Literal is not valid Long " + x)
      case x =>
        numericText(x).flatMap(text => numeric(text)(_.toLong)) match
          case Some(v) => Success(v)
          case None    => DeserializationFailure("Expected Long as YamlInt, but got " + x)

  /** `Float` as `!!float` (§10.3). */
  given floatFormat: YamlFormat[Float] with
    def write(x: Float): YamlNode = YamlFloat(YamlBigInfFloat(x.toDouble))
    def read(value: YamlNode) = value match
      case YamlFloat(Left(YamlNaN))    => Success(Float.NaN)
      case YamlFloat(Left(YamlNegInf)) => Success(Float.NegativeInfinity)
      case YamlFloat(Left(YamlPosInf)) => Success(Float.PositiveInfinity)
      case YamlFloat(Right(x))         =>
        val f = x.toFloat
        if f.isInfinite then DeserializationFailure("Literal is out of Float range " + x)
        else Success(f)
      case YamlInt(x) =>
        if x.isValidFloat then Success(x.toFloat)
        else DeserializationFailure("Literal is not valid Float " + x)
      case x =>
        numericText(x).flatMap(text => numeric(text)(_.toFloat)) match
          case Some(v) => Success(v)
          case None    => DeserializationFailure("Expected Float as YamlFloat, but got " + x)

  /** `Double` as `!!float` (§10.3). */
  given doubleFormat: YamlFormat[Double] with
    def write(x: Double): YamlNode = YamlFloat(YamlBigInfFloat(x))
    def read(value: YamlNode) = value match
      case YamlFloat(Left(YamlNaN))    => Success(Double.NaN)
      case YamlFloat(Left(YamlNegInf)) => Success(Double.NegativeInfinity)
      case YamlFloat(Left(YamlPosInf)) => Success(Double.PositiveInfinity)
      case YamlFloat(Right(x))         =>
        val d = x.toDouble
        if d.isInfinite then DeserializationFailure("Literal is out of Double range " + x)
        else Success(d)
      case YamlInt(x) =>
        if x.isValidDouble then Success(x.toDouble)
        else DeserializationFailure("Literal is not valid Double " + x)
      case x =>
        numericText(x).flatMap(text => numeric(text)(_.toDouble)) match
          case Some(v) => Success(v)
          case None    => DeserializationFailure("Expected Double as YamlFloat, but got " + x)

  /** `BigDecimal` as `!!float` (§10.3). */
  given bigDecimalFormat: YamlFormat[BigDecimal] with
    def write(x: BigDecimal): YamlNode =
      if x == null then YamlNull()
      else YamlFloat(YamlBigInfFloat(x))
    def read(value: YamlNode) = value match
      case YamlFloat(Left(YamlNaN))    => DeserializationFailure("Cannot represent NaN as BigDecimal")
      case YamlFloat(Left(YamlNegInf)) => DeserializationFailure("Cannot represent NegativeInfinity as BigDecimal")
      case YamlFloat(Left(YamlPosInf)) => DeserializationFailure("Cannot represent PositiveInfinity as BigDecimal")
      case YamlFloat(Right(x))         => Success(x)
      case YamlInt(x)                  => Success(BigDecimal(x))
      case x                           =>
        numericText(x).flatMap(text => numeric(text)(BigDecimal(_))) match
          case Some(v) => Success(v)
          case None    => DeserializationFailure("Expected BigDecimal as YamlFloat, but got " + x)

  /** `BigInt` as `!!int` (§10.3). */
  given bigIntFormat: YamlFormat[BigInt] with
    def write(x: BigInt): YamlNode =
      if x == null then YamlNull()
      else YamlInt(x)
    def read(value: YamlNode) = value match
      case YamlInt(x) => Success(x)
      case x          =>
        numericText(x).flatMap(text => numeric(text)(BigInt(_))) match
          case Some(v) => Success(v)
          case None    => DeserializationFailure("Expected BigInt as YamlInt, but got " + x)

  /** `Unit` as `!!null` (§10.3). */
  given unitFormat: YamlFormat[Unit] with
    def write(x: Unit): YamlNode = YamlNull()
    def read(value: YamlNode) = Success({})

  /** `Boolean` as `!!bool` (§10.3). */
  given booleanFormat: YamlFormat[Boolean] with
    def write(x: Boolean): YamlNode = YamlBool(x)
    def read(value: YamlNode) = value match
      case YamlBool(x) => Success(x)
      case x           => DeserializationFailure("Expected YamlBoolean, but got " + x)

  /** `Char` as a single-character `!!str` (§10.3). */
  given charFormat: YamlFormat[Char] with
    def write(x: Char): YamlNode = YamlStr(String.valueOf(x))
    def read(value: YamlNode) = value match
      case YamlStr(x) if x.length == 1 => Success(x.charAt(0))
      case x                           => DeserializationFailure("Expected single-character YamlString, but got " + x)

  /** `String` as `!!str` (§10.3). */
  given stringFormat: YamlFormat[String] with
    def write(x: String): YamlNode =
      if x == null then YamlNull()
      else YamlStr(x)
    def read(value: YamlNode) = value match
      case YamlStr(x) => Success(x)
      case x          =>
        lenientText(x) match
          case Some(text) => Success(text)
          case None       => DeserializationFailure("Expected String as YamlString, but got " + x)

  /** `Symbol` as `!!str` (§10.3). */
  given symbolFormat: YamlFormat[Symbol] with
    def write(x: Symbol): YamlNode = YamlStr(x.name)
    def read(value: YamlNode) = value match
      case YamlStr(x) => Success(Symbol(x))
      case x          => DeserializationFailure("Expected Symbol as YamlString, but got " + x)

  /** `java.util.Date` as `!!timestamp` (yaml.org type). */
  given dateFormat: YamlFormat[Date] with
    def write(x: Date): YamlNode =
      if x == null then YamlNull()
      else
        val defz = ZoneOffset.UTC
        val millis = x.getTime
        val nanos = 1000000 * (millis % 1000).toInt
        val ldt = LocalDateTime.ofEpochSecond(millis / 1000, nanos, defz)
        YamlTimestamp(ZonedDateTime.of(ldt, defz))
    def read(value: YamlNode) = value match
      case YamlTimestamp(x) => Success(new Date(x.toInstant.toEpochMilli))
      case x                => DeserializationFailure("Expected Date as YamlDate, but got " + x)

  /** `ZonedDateTime` as `!!timestamp` (yaml.org type). */
  given zonedDateTimeFormat: YamlFormat[ZonedDateTime] with
    def write(x: ZonedDateTime): YamlNode = YamlTimestamp(x)
    def read(value: YamlNode) = value match
      case YamlTimestamp(x) => Success(x)
      case x                => DeserializationFailure("Expected Date as YamlDate, but got " + x)

  /** `Option` as the value itself, `!!null` for `None` (§10.3). */
  given optionFormat[A: YamlFormat]: YamlFormat[Option[A]] with
    def write(option: Option[A]): YamlNode = option match
      case Some(x) => x.toYaml
      case None    => YamlNull()
    def read(value: YamlNode) = value match
      case _: YamlNull => Success(None)
      case x           => x.as[A].map(Some(_))

  /** `Either` tried as left, then right (§10.3). */
  given eitherFormat[A: YamlFormat, B: YamlFormat]: YamlFormat[Either[A, B]] with
    def write(either: Either[A, B]): YamlNode = either match
      case Right(a) => a.toYaml
      case Left(b)  => b.toYaml
    def read(value: YamlNode) =
      (value.as[A], value.as[B]) match
        case (Success(a), Failure(_)) => Success(Left(a))
        case (Failure(_), Success(b)) => Success(Right(b))
        case (Success(_), Success(_)) =>
          DeserializationFailure(
            "Ambiguous Either value: can be read as both " +
              "Left and Right values"
          )
        case (Failure(ea), Failure(eb)) =>
          DeserializationFailure(
            "Could not read Either value nor: " + ea.getMessage
              + " neither " + eb.getMessage
          )

  /** A simple enum (parameterless cases) as a `!!str`, by case name.
    *
    * The cases are passed explicitly because `Mirror` widens enum case types, so they cannot be enumerated at compile
    * time (`constValue` needs singleton types): `enumFormat(Color.values)`. The default name is `toString`; pass `name`
    * when the wire name differs (for example a lowercase field of the case).
    */
  def enumFormat[A <: reflect.Enum](
      values: Iterable[A],
      name: A => String = (value: A) => value.toString
  ): YamlFormat[A] = new YamlFormat[A]:
    def write(value: A): YamlNode = YamlStr(name(value))
    def read(node: YamlNode): Try[A] =
      stringFormat
        .read(node)
        .flatMap: text =>
          values.find(name(_) == text) match
            case Some(value) => Success(value)
            case None        =>
              DeserializationFailure(
                s"Unknown enum case '$text'; expected one of: ${values.map(name).mkString(", ")}"
              )

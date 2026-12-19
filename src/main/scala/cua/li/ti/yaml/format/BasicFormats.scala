package cua.li.ti.yaml.format

import cua.li.ti.yaml.model.*

import java.time.*
import java.util.Date

import scala.util.{Failure, Success}

/** Provides the formats for the most important Scala types.
  */
trait BasicFormats:

  /** `Byte` as `!!int` (§10.3). */
  given byteFormat: YamlFormat[Byte] with
    def write(x: Byte): YamlNode = YamlInt(BigInt(x))
    def read(value: YamlNode) = value match
      case YamlInt(x) =>
        if x.isValidByte then Success(x.toByte)
        else DeserializationFailure("Literal is not valid Byte " + x)
      case x => DeserializationFailure("Expected Byte as YamlInt, but got " + x)

  /** `Short` as `!!int` (§10.3). */
  given shortFormat: YamlFormat[Short] with
    def write(x: Short): YamlNode = YamlInt(BigInt(x))
    def read(value: YamlNode) = value match
      case YamlInt(x) =>
        if x.isValidShort then Success(x.toShort)
        else DeserializationFailure("Literal is not valid Short " + x)
      case x => DeserializationFailure("Expected Short as YamlInt, but got " + x)

  /** `Int` as `!!int` (§10.3). */
  given intFormat: YamlFormat[Int] with
    def write(x: Int): YamlNode = YamlInt(BigInt(x))
    def read(value: YamlNode) = value match
      case YamlInt(x) =>
        if x.isValidInt then Success(x.toInt)
        else DeserializationFailure("Literal is not valid Int " + x)
      case x => DeserializationFailure("Expected Int as YamlInt, but got " + x)

  /** `Long` as `!!int` (§10.3). */
  given longFormat: YamlFormat[Long] with
    def write(x: Long): YamlNode = YamlInt(BigInt(x))
    def read(value: YamlNode) = value match
      case YamlInt(x) =>
        if x.isValidLong then Success(x.toLong)
        else DeserializationFailure("Literal is not valid Long " + x)
      case x => DeserializationFailure("Expected Long as YamlInt, but got " + x)

  /** `Float` as `!!float` (§10.3). */
  given floatFormat: YamlFormat[Float] with
    def write(x: Float): YamlNode = YamlFloat(YamlBigInfFloat(x.toDouble))
    def read(value: YamlNode) = value match
      case YamlFloat(Left(YamlNaN))    => Success(Float.NaN)
      case YamlFloat(Left(YamlNegInf)) => Success(Float.NegativeInfinity)
      case YamlFloat(Left(YamlPosInf)) => Success(Float.PositiveInfinity)
      case YamlFloat(Right(x))         =>
        if x.isBinaryFloat then Success(x.toFloat)
        else DeserializationFailure("Literal is not valid Float " + x)
      case x => DeserializationFailure("Expected Float as YamlFloat, but got " + x)

  /** `Double` as `!!float` (§10.3). */
  given doubleFormat: YamlFormat[Double] with
    def write(x: Double): YamlNode = YamlFloat(YamlBigInfFloat(x))
    def read(value: YamlNode) = value match
      case YamlFloat(Left(YamlNaN))    => Success(Double.NaN)
      case YamlFloat(Left(YamlNegInf)) => Success(Double.NegativeInfinity)
      case YamlFloat(Left(YamlPosInf)) => Success(Double.PositiveInfinity)
      case YamlFloat(Right(x))         =>
        if x.isBinaryDouble then Success(x.toDouble)
        else DeserializationFailure("Literal is not valid Double " + x)
      case x => DeserializationFailure("Expected Double as YamlFloat, but got " + x)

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
      case x                           => DeserializationFailure("Expected BigDecimal as YamlFloat, but got " + x)

  /** `BigInt` as `!!int` (§10.3). */
  given bigIntFormat: YamlFormat[BigInt] with
    def write(x: BigInt): YamlNode =
      if x == null then YamlNull()
      else YamlInt(x)
    def read(value: YamlNode) = value match
      case YamlInt(x) => Success(x)
      case x          => DeserializationFailure("Expected BigInt as YamlInt, but got " + x)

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
      case x          => DeserializationFailure("Expected String as YamlString, but got " + x)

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

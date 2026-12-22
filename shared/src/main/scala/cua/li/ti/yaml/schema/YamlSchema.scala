package cua.li.ti.yaml.schema

import cua.li.ti.yaml.graph.{CollectionStyle, MappingNode, ScalarNode, ScalarStyle, SequenceNode}
import cua.li.ti.yaml.model.*

import java.time.{LocalDate, LocalDateTime, LocalTime, ZoneOffset, ZonedDateTime}
import java.time.format.DateTimeFormatter
import java.util.Base64

import scala.collection.mutable
import scala.util.control.NonFatal

/** Resolves the tag of a representation node and constructs the corresponding YamlNode. Implementations follow §10 of
  * the YAML 1.2 specification.
  */
trait YamlSchema:
  /** The schema name (failsafe, json, core, types). */
  def name: String

  /** §6.8.2: tag handle context of the document being constructed. */
  def context: YamlTagContext

  /** §10: constructs a scalar node, resolving its tag. */
  def constructScalar(value: String, style: ScalarStyle, explicitTag: Option[YamlTag]): Either[String, YamlNode]

  /** §10: constructs a sequence node, resolving its tag. */
  def constructSequence(items: Vector[YamlNode], explicitTag: Option[YamlTag]): Either[String, YamlNode]

  /** §10: constructs a mapping node, resolving its tag. */
  def constructMapping(entries: Vector[(YamlNode, YamlNode)], explicitTag: Option[YamlTag]): Either[String, YamlNode]

  /** §3.2.1.1 requires unique keys, but the yaml-test-suite (and most YAML applications) expect duplicate keys to load
    * with last-wins. Strict mode rejects them.
    */
  def allowDuplicateKeys: Boolean = true

  /** §6.8.2: defines a `%TAG` handle for the current document. */
  def define(handle: String, prefix: String): Unit = context.define(handle, prefix)

  /** §6.8.2: resets tag handles to the defaults (`!` and `!!`). */
  def reset(): Unit = context.reset()

object YamlSchema:
  /** §6.9.1: the absolute URI of a tag property. */
  def tagUri(tag: YamlTag)(using context: YamlTagContext): String = tag match
    case YamlNonSpecificTag    => "!"
    case YamlVerbatimTag(uri)  => uri
    case YamlScopedTag(h, sfx) => context.prefix(h) + sfx

  /** The timestamp regexes (the only remaining ones), compiled once per JVM (they are immutable and thread-safe; the
    * tag context is not shared). Numeric scalars are classified by [[Numbers]] instead.
    */
  private[schema] object Patterns:
    import java.util.regex.Pattern
    val TimestampDate: Pattern = Pattern.compile("\\d{4}-\\d{1,2}-\\d{1,2}")
    val TimestampDateTime: Pattern =
      Pattern.compile(
        "(\\d{4}-\\d{1,2}-\\d{1,2})[Tt ]+(\\d{1,2}):(\\d{2}):(\\d{2})(\\.\\d*)?([ \\t]*(Z|[-+]\\d{1,2}(?::?\\d{2})?))?"
      )

    /** Full-match of a precompiled pattern (the regexes are the §10.3 rules). */
    def matches(pattern: Pattern, value: String): Boolean = pattern.matcher(value).matches()

  // §10.3: the exact scalar spellings of !!null and !!bool. These are checked
  // before any regex; the sets are exactly the languages of CoreNull/CoreBool
  // (kept as an oracle in SchemaDispatchSuite).
  val CoreNullStrings: Set[String] = Set("", "~", "null", "Null", "NULL")
  val CoreTrueStrings: Set[String] = Set("true", "True", "TRUE")
  val CoreFalseStrings: Set[String] = Set("false", "False", "FALSE")
  val JsonNullStrings: Set[String] = Set("null")
  val JsonTrueStrings: Set[String] = Set("true")
  val JsonFalseStrings: Set[String] = Set("false")

  /** First characters of every `!!int`/`!!float` form: everything else can skip the resolution regexes entirely.
    */
  def startsNumber(value: String): Boolean =
    value.nonEmpty && "-+.0123456789".indexOf(value.head) >= 0

  val StrTag = "tag:yaml.org,2002:str"
  val MapTag = "tag:yaml.org,2002:map"
  val SeqTag = "tag:yaml.org,2002:seq"
  val NullTag = "tag:yaml.org,2002:null"
  val BoolTag = "tag:yaml.org,2002:bool"
  val IntTag = "tag:yaml.org,2002:int"
  val FloatTag = "tag:yaml.org,2002:float"
  val BinaryTag = "tag:yaml.org,2002:binary"
  val TimestampTag = "tag:yaml.org,2002:timestamp"
  val SetTag = "tag:yaml.org,2002:set"
  val OmapTag = "tag:yaml.org,2002:omap"
  val PairsTag = "tag:yaml.org,2002:pairs"

  /** §6.9.1: true when the tag is absent or the non-specific `!`. */
  def isNonSpecific(tag: Option[YamlTag]): Boolean = tag.isEmpty || tag.contains(YamlNonSpecificTag)

  /** The yaml.org `!!binary` type: Base64 (MIME) decoding (§10.3 extension). */
  def base64(value: String): Either[String, YamlBinary] =
    try Right(YamlBinary(Base64.getMimeDecoder.decode(value)))
    catch case NonFatal(e) => Left(s"invalid base64: ${e.getMessage}")

  /** The yaml.org `!!timestamp` type (date / date-time forms; §10.3 extension).
    *
    * The regexes only check the shape, so every field conversion is guarded: out-of-range values (month 13, hour 25,
    * offset `+99`) are reported as errors, never thrown.
    */
  def timestamp(value: String): Either[String, YamlTimestamp] =
    val s = value.trim
    val dateOnly = YamlSchema.Patterns.TimestampDate.matcher(s)
    val dateTime = YamlSchema.Patterns.TimestampDateTime.matcher(s)
    if dateOnly.matches() then
      try Right(YamlTimestamp(LocalDate.parse(s).atStartOfDay(ZoneOffset.UTC)))
      catch case NonFatal(e) => Left(e.getMessage)
    else if dateTime.matches() then
      val fraction = Option(dateTime.group(5))
      val zone = Option(dateTime.group(7))
      val fractionPart = fraction.map(_.drop(1)).getOrElse("")
      val nanos = if fractionPart.isEmpty then 0 else (fractionPart + "0" * 9).take(9).toInt
      for
        day <- guard(LocalDate.parse(dateTime.group(1)), _.getMessage)
        time <- guard(
          LocalTime.of(dateTime.group(2).toInt, dateTime.group(3).toInt, dateTime.group(4).toInt),
          _.getMessage
        )
        offset <- parseOffset(zone, value)
        zoned <- guard(
          ZonedDateTime.of(LocalDateTime.of(day, time).withNano(nanos), offset),
          _ => s"invalid timestamp: $value"
        )
      yield YamlTimestamp(zoned)
    else
      guard(ZonedDateTime.parse(s, DateTimeFormatter.ISO_DATE_TIME), _ => s"invalid timestamp: $value")
        .map(YamlTimestamp.apply)

  /** Runs a conversion, reporting its failure instead of throwing it. */
  private def guard[A](value: => A, message: Throwable => String): Either[String, A] =
    try Right(value)
    catch case NonFatal(e) => Left(message(e))

  /** The zone offset of a date-time timestamp (UTC when absent). */
  private def parseOffset(zone: Option[String], value: String): Either[String, ZoneOffset] =
    zone.filter(_.nonEmpty) match
      case None    => Right(ZoneOffset.UTC)
      case Some(z) => parseZone(z).toRight(s"invalid timestamp: $value")

  /** Parses a timestamp time zone offset (`Z`, `+h`, `+h:mm`, `+hhmm`), or `None` when malformed or out of range. */
  private def parseZone(zone: String): Option[ZoneOffset] =
    val z = zone.trim
    if z == "Z" then Some(ZoneOffset.UTC)
    else
      val sign = if z.startsWith("-") then -1 else 1
      val body = z.drop(1)
      val (h, m) =
        if body.contains(":") then
          body.split(":") match
            case Array(h, m) => (h.toIntOption, m.toIntOption)
            case _           => (None, None)
        else if body.length > 2 then (body.take(body.length - 2).toIntOption, body.takeRight(2).toIntOption)
        else (body.toIntOption, Some(0))
      for
        hh <- h
        mm <- m
        offset <-
          try Some(ZoneOffset.ofHoursMinutes(sign * hh, sign * mm))
          catch case NonFatal(_) => None
      yield offset

/** Common machinery: tag checks, mapping construction with merge keys and duplicate detection, and the yaml.org type
  * extensions.
  */
trait YamlSchemaSupport extends YamlSchema:
  import YamlSchema.*

  /** Whether the optional yaml.org types (binary, timestamp, set, omap, pairs) are constructed (an extension of §10.3).
    */
  protected def extendedTypes: Boolean = false

  /** §6.9.1: non-specific tag check. */
  protected def isNonSpecific(tag: Option[YamlTag]): Boolean = YamlSchema.isNonSpecific(tag)

  /** §6.9.1: the absolute URI of a tag property. */
  def uri(tag: YamlTag): String = tagUri(tag)(using context)

  /** §10: a tag was applied to the wrong kind of node. */
  protected def wrongKind(tag: YamlTag, expected: String): Either[String, YamlNode] =
    Left(s"tag ${uri(tag)} cannot be applied to a $expected node")

  /** §10.1/§10.3: default sequence construction (`!!seq`, `!!omap`, `!!pairs`). */
  protected def constructSequenceDefault(
      items: Vector[YamlNode],
      explicitTag: Option[YamlTag]
  ): Either[String, YamlNode] =
    explicitTag match
      case Some(t) if !isNonSpecific(Some(t)) && !uri(t).startsWith("tag:yaml.org,2002:") =>
        Right(YamlSeq(items.toSeq)) // partial representation: unknown tag
      case Some(t) if !isNonSpecific(Some(t)) && uri(t) == SeqTag                   => Right(YamlSeq(items.toSeq))
      case Some(t) if !isNonSpecific(Some(t)) && uri(t) == OmapTag && extendedTypes =>
        singlePairs(items, "!!omap").map(pairs => YamlOrderedMap(mutable.LinkedHashMap(pairs*)))
      case Some(t) if !isNonSpecific(Some(t)) && uri(t) == PairsTag && extendedTypes =>
        singlePairs(items, "!!pairs").map(pairs => YamlPairs(pairs.map { case (k, v) => YamlKeyValue(k, v) }))
      case Some(t) if !isNonSpecific(Some(t)) && uri(t) == MapTag => wrongKind(t, "sequence")
      case _                                                      => Right(YamlSeq(items.toSeq))

  /** §10.3: `!!omap`/`!!pairs` entries must be single-pair mappings. */
  private def singlePairs(items: Vector[YamlNode], tag: String): Either[String, Vector[(YamlNode, YamlNode)]] =
    items.foldLeft[Either[String, Vector[(YamlNode, YamlNode)]]](Right(Vector.empty)): (acc, item) =>
      for
        done <- acc
        pair <- item match
          case m: YamlMapNode if m.pairs.size == 1 => Right(m.pairs.head)
          case other                               => Left(s"$tag entries must be single-pair mappings, got $other")
      yield done :+ pair

  /** §10.1/§10.3: default mapping construction with merge keys and the unique-key requirement of §3.2.1.1.
    */
  protected def constructMappingDefault(
      entries: Vector[(YamlNode, YamlNode)],
      explicitTag: Option[YamlTag]
  ): Either[String, YamlNode] =
    // Most mappings have no << key: build the map in one pass and only pay
    // the merge machinery when it is actually used.
    var hasMerge = false
    var i = 0
    while !hasMerge && i < entries.length do
      if isMergeKey(entries(i)._1) then hasMerge = true
      i += 1
    if !hasMerge then
      val pairs = mutable.LinkedHashMap.empty[YamlNode, YamlNode]
      var error: String = null
      var j = 0
      while error == null && j < entries.length do
        val (k, v) = entries(j)
        if pairs.contains(k) && !allowDuplicateKeys then error = s"duplicate mapping key $k"
        else pairs.put(k, v)
        j += 1
      if error != null then Left(error) else constructMapped(pairs, explicitTag)
    else
      mergeEntries(entries).flatMap: finalEntries =>
        finalEntries
          .foldLeft[Either[String, mutable.LinkedHashMap[YamlNode, YamlNode]]](Right(mutable.LinkedHashMap.empty)):
            case (acc, (k, v)) =>
              acc.flatMap: pairs =>
                if pairs.contains(k) && !allowDuplicateKeys then Left(s"duplicate mapping key $k")
                else
                  pairs.put(k, v); Right(pairs)
          .flatMap(constructMapped(_, explicitTag))

  /** §10: applies the explicit tag to an already-built mapping. */
  private def constructMapped(
      pairs: mutable.LinkedHashMap[YamlNode, YamlNode],
      explicitTag: Option[YamlTag]
  ): Either[String, YamlNode] =
    explicitTag match
      case Some(t) if !isNonSpecific(Some(t)) && !uri(t).startsWith("tag:yaml.org,2002:") =>
        Right(YamlMap(pairs)) // partial representation: unknown tag
      case Some(t) if !isNonSpecific(Some(t)) && uri(t) == MapTag                  => Right(YamlMap(pairs))
      case Some(t) if !isNonSpecific(Some(t)) && uri(t) == SetTag && extendedTypes =>
        Right(YamlSet(pairs.keySet.toSet))
      case Some(t) if !isNonSpecific(Some(t)) && uri(t) == SeqTag => wrongKind(t, "mapping")
      case _                                                      => Right(YamlMap(pairs))

  /** Expands `<<` merge keys (yaml.org merge type): explicit keys win over merged ones, earlier merged mappings win
    * over later ones.
    */
  private def mergeEntries(entries: Vector[(YamlNode, YamlNode)]): Either[String, Vector[(YamlNode, YamlNode)]] =
    val explicit = entries.filterNot { case (k, _) => isMergeKey(k) }
    val merged = entries.collect { case (k, v) if isMergeKey(k) => v }
    val mergedPairs = merged.foldLeft[Either[String, Vector[(YamlNode, YamlNode)]]](Right(Vector.empty)):
      case (acc, m: YamlMapNode) => acc.map(_ ++ m.pairs.toVector)
      case (acc, YamlSeq(items)) =>
        acc.map(_ ++ items.collect { case m: YamlMapNode => m.pairs.toVector }.flatten)
      case (_, other) => Left(s"merge key requires a mapping or a sequence of mappings, got $other")
    // Explicit keys win over merged ones; earlier merged mappings win over
    // later ones. Explicit duplicates are kept so they can be reported.
    val explicitKeys = explicit.map(_._1).toSet
    val seenMerged = mutable.Set.empty[YamlNode]
    mergedPairs.map: pairs =>
      val mergedOnly = pairs
        .filterNot { case (k, _) => explicitKeys.contains(k) }
        .filter:
          case (k, _) =>
            if seenMerged.contains(k) then false
            else
              seenMerged += k; true
      explicit ++ mergedOnly

  /** True for the yaml.org merge key `<<`. */
  private def isMergeKey(key: YamlNode): Boolean = key match
    case YamlStr("<<") => true
    case _             => false

  /** §10: default scalar construction for an explicit tag. */
  protected def constructScalarDefault(value: String, explicitTag: Option[YamlTag]): Either[String, YamlNode] =
    explicitTag.filter(t => !isNonSpecific(Some(t))) match
      case None    => Right(YamlStr(value))
      case Some(t) =>
        uri(t) match
          case StrTag       => Right(YamlStr(value))
          case NullTag      => Right(YamlNull())
          case BoolTag      => parseBool(value).map(YamlBool.apply)
          case IntTag       => parseInt(value).map(YamlInt.apply)
          case FloatTag     => parseFloat(value).map(YamlFloat.apply)
          case BinaryTag    => if extendedTypes then base64(value) else Right(YamlStr(value))
          case TimestampTag => if extendedTypes then timestamp(value) else Right(YamlStr(value))
          case _            => Right(YamlStr(value)) // partial representation: unknown tag

  /** §10.3: `!!bool` resolution (`true|True|TRUE|false|False|FALSE`). */
  protected def parseBool(value: String): Either[String, Boolean] = value match
    case "true" | "True" | "TRUE"    => Right(true)
    case "false" | "False" | "FALSE" => Right(false)
    case other                       => Left(s"invalid boolean: $other")

  /** §10.3: `!!int` resolution (decimal, `0o` octal, `0x` hexadecimal).
    *
    * Extension: `_` digit separators (YAML 1.1 style) are ignored when present.
    */
  protected def parseInt(value: String): Either[String, BigInt] =
    val v = if value.indexOf('_') >= 0 then value.replace("_", "") else value
    try
      if Numbers.decimalInt(v) then Right(BigInt(v))
      else if Numbers.octalInt(v) then Right(BigInt(v.drop(2), 8))
      else if Numbers.hexInt(v) then Right(BigInt(v.drop(2), 16))
      else Left(s"invalid integer: $value")
    catch case _: NumberFormatException => Left(s"invalid integer: $value")

  /** §10.3: `!!float` resolution (including `.inf`/`.nan` forms).
    *
    * Extension: `_` digit separators (YAML 1.1 style) are ignored when present.
    */
  protected def parseFloat(value: String): Either[String, YamlBigInfFloat] =
    val v = if value.indexOf('_') >= 0 then value.replace("_", "") else value
    v match
      case ".inf" | ".Inf" | ".INF" | "+.inf" | "+.Inf" | "+.INF" => Right(Left(YamlPosInf))
      case "-.inf" | "-.Inf" | "-.INF"                            => Right(Left(YamlNegInf))
      case ".nan" | ".NaN" | ".NAN"                               => Right(Left(YamlNaN))
      case _                                                      =>
        try Right(Right(BigDecimal(v)))
        catch case _: NumberFormatException => Left(s"invalid float: $value")

/** §10.1 Failsafe schema. */
class YamlFailsafeSchema extends YamlSchemaSupport:
  val name = "failsafe"
  val context: YamlTagContext = YamlTagContext()

  /** §10.1: failsafe scalars are always `!!str`. */
  def constructScalar(value: String, style: ScalarStyle, explicitTag: Option[YamlTag]): Either[String, YamlNode] =
    constructScalarDefault(value, explicitTag)

  /** §10.1: failsafe sequences are `!!seq`. */
  def constructSequence(items: Vector[YamlNode], explicitTag: Option[YamlTag]): Either[String, YamlNode] =
    constructSequenceDefault(items, explicitTag)

  /** §10.1: failsafe mappings are `!!map`. */
  def constructMapping(entries: Vector[(YamlNode, YamlNode)], explicitTag: Option[YamlTag]): Either[String, YamlNode] =
    constructMappingDefault(entries, explicitTag)

/** §10.2 JSON schema. */
class YamlJsonSchema extends YamlSchemaSupport:
  import YamlSchema.Patterns
  val name = "json"
  val context: YamlTagContext = YamlTagContext()

  /** §10.2: JSON scalar resolution (plain scalars must match JSON forms). */
  def constructScalar(value: String, style: ScalarStyle, explicitTag: Option[YamlTag]): Either[String, YamlNode] =
    explicitTag match
      case Some(YamlNonSpecificTag)           => Right(YamlStr(value))
      case Some(t)                            => constructScalarDefault(value, Some(t))
      case None if style == ScalarStyle.Plain =>
        // §10.2 has exactly one spelling each (the Json*Strings sets document the rule).
        value match
          case "null"  => Right(YamlNull())
          case "true"  => Right(YamlBool(true))
          case "false" => Right(YamlBool(false))
          case _       =>
            Numbers.jsonNumber(value) match
              case Numbers.JsonNumber.Int   => Right(YamlInt(BigInt(value)))
              case Numbers.JsonNumber.Float => parseFloat(value).map(YamlFloat.apply)
              case Numbers.JsonNumber.Not   =>
                Left(s"plain scalar '$value' does not match any JSON-schema tag")
      case None => Right(YamlStr(value))

  /** §10.2: JSON sequences are `!!seq`. */
  def constructSequence(items: Vector[YamlNode], explicitTag: Option[YamlTag]): Either[String, YamlNode] =
    constructSequenceDefault(items, explicitTag)

  /** §10.2: JSON mappings are `!!map`. */
  def constructMapping(entries: Vector[(YamlNode, YamlNode)], explicitTag: Option[YamlTag]): Either[String, YamlNode] =
    constructMappingDefault(entries, explicitTag)

/** §10.3 Core schema. */
class YamlCoreSchema extends YamlSchemaSupport:
  import YamlSchema.Patterns
  val name = "core"
  val context: YamlTagContext = YamlTagContext()

  /** §10.3: Core schema scalar resolution (plain scalars only). */
  def constructScalar(value: String, style: ScalarStyle, explicitTag: Option[YamlTag]): Either[String, YamlNode] =
    explicitTag match
      case Some(YamlNonSpecificTag)           => Right(YamlStr(value))
      case Some(t)                            => constructScalarDefault(value, Some(t))
      case None if style == ScalarStyle.Plain =>
        // §10.3 has a fixed set of spellings (the Core*Strings sets document the rule).
        value match
          case "" | "~" | "null" | "Null" | "NULL" => Right(YamlNull())
          case "true" | "True" | "TRUE"            => Right(YamlBool(true))
          case "false" | "False" | "FALSE"         => Right(YamlBool(false))
          case _                                   =>
            Numbers.coreNumber(value) match
              case Numbers.CoreNumber.Decimal | Numbers.CoreNumber.Octal | Numbers.CoreNumber.Hex =>
                parseInt(value).map(YamlInt.apply)
              case Numbers.CoreNumber.Float | Numbers.CoreNumber.Infinity | Numbers.CoreNumber.NaN =>
                parseFloat(value).map(YamlFloat.apply)
              case Numbers.CoreNumber.Not => Right(YamlStr(value))
      case None => Right(YamlStr(value))

  /** §10.3: Core sequences are `!!seq`. */
  def constructSequence(items: Vector[YamlNode], explicitTag: Option[YamlTag]): Either[String, YamlNode] =
    constructSequenceDefault(items, explicitTag)

  /** §10.3: Core mappings are `!!map`. */
  def constructMapping(entries: Vector[(YamlNode, YamlNode)], explicitTag: Option[YamlTag]): Either[String, YamlNode] =
    constructMappingDefault(entries, explicitTag)

/** §10.3 Core plus the yaml.org type extensions (binary, timestamp, set, omap, pairs).
  */
class YamlTypesSchema extends YamlCoreSchema:
  override val name = "types"

  /** Enables the yaml.org type extensions. */
  override protected def extendedTypes: Boolean = true

/** The schema used by [[cua.li.ti.yaml.parser.YamlParser.parse]]: §10.3 Core plus the yaml.org types.
  */
object YamlDefaultSchema extends YamlTypesSchema

package cua.li.ti.yaml.model

import java.time.ZonedDateTime
import scala.collection.mutable

/** Root of the constructed YAML AST (§3.2.2 representation graph after construction, §10).
  *
  * The hierarchy is sealed: every case lives in this file.
  */
sealed abstract class YamlNode

/** A node that behaves like a mapping (see [[YamlMap]] and [[YamlOrderedMap]]). */
trait YamlMapNode:
  this: YamlNode =>

  /** The mapping entries, in document order (§10.3 `!!map`). */
  def pairs: mutable.Map[YamlNode, YamlNode]

  /** Looks up a key (§10.3). */
  def key(k: YamlNode): Option[YamlNode] = pairs.get(k)

  /** Whether a key is present (§10.3). */
  def has(k: YamlNode): Boolean = pairs.contains(k)

  /** Transforms the entries with a partial function. */
  def map[K, V](f: PartialFunction[(YamlNode, YamlNode), (K, V)]): mutable.Map[K, V] = pairs map f

// Collection tags

/** A single key/value entry, used by `!!pairs` and `!!omap` (§10.3). */
case class YamlKeyValue(key: YamlNode, value: YamlNode) extends YamlNode

/** §10.3: `!!map` - unordered mapping of key/value pairs. */
case class YamlMap(pairs: mutable.Map[YamlNode, YamlNode]) extends YamlNode with YamlMapNode

/** `!!omap` - ordered sequence of key/value pairs (yaml.org type). */
case class YamlOrderedMap(pairs: mutable.Map[YamlNode, YamlNode]) extends YamlNode with YamlMapNode

/** `!!pairs` - ordered sequence of key/value pairs allowing duplicates (yaml.org type). */
case class YamlPairs(values: Seq[YamlKeyValue]) extends YamlNode

/** `!!set` - unordered set of unique values (yaml.org type). */
case class YamlSet(values: Set[YamlNode]) extends YamlNode

/** §10.3: `!!seq` - sequence of arbitrary values. */
case class YamlSeq(values: Seq[YamlNode]) extends YamlNode

// Scalar tags

/** §7.1: an unresolved alias, kept as a partial representation for cyclic references that the immutable AST cannot
  * express.
  */
case class YamlAlias(name: String) extends YamlNode

/** `!!binary` - binary data as raw bytes (yaml.org type). */
case class YamlBinary(b: Array[Byte]) extends YamlNode:
  /** Structural equality over the underlying bytes. */
  override def equals(other: Any): Boolean = other match
    case YamlBinary(that) => java.util.Arrays.equals(b, that)
    case _                => false

  /** Hash consistent with the byte-array equality. */
  override def hashCode(): Int = java.util.Arrays.hashCode(b)

/** §10.3: `!!bool`. */
case class YamlBool(b: Boolean) extends YamlNode

/** §10.3: `!!float`. */
case class YamlFloat(f: YamlBigInfFloat) extends YamlNode

/** §10.3: `!!int`. */
case class YamlInt(i: BigInt) extends YamlNode

/** §10.3: `!!null`. */
case class YamlNull() extends YamlNode

/** §10.3: `!!str`. */
case class YamlStr(s: String) extends YamlNode

/** `!!timestamp` (yaml.org type). */
case class YamlTimestamp(zdt: ZonedDateTime) extends YamlNode

/** A non-finite `!!float` value (yaml.org float type, §10.3). */
sealed trait YamlNonFloat

/** Positive infinity (`.inf`). */
case object YamlPosInf extends YamlNonFloat:
  override def toString: String = ".inf"

/** Negative infinity (`-.inf`). */
case object YamlNegInf extends YamlNonFloat:
  override def toString: String = "-.inf"

/** Not a number (`.nan`). */
case object YamlNaN extends YamlNonFloat:
  override def toString: String = ".nan"

/** A `!!float` value: either a finite BigDecimal or a non-finite marker. */
object YamlBigInfFloat:
  /** Classifies a `Double` into a finite value or a non-finite marker. */
  def apply(v: Double): YamlBigInfFloat = v match
    case _ if v.isNaN         => Left(YamlNaN)
    case _ if v.isNegInfinity => Left(YamlNegInf)
    case _ if v.isPosInfinity => Left(YamlPosInf)
    case _                    => Right(BigDecimal.valueOf(v))

  /** Lifts a finite `BigDecimal`. */
  def apply(bd: BigDecimal): YamlBigInfFloat = Right(bd)

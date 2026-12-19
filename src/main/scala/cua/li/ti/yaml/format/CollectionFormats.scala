package cua.li.ti.yaml.format

import cua.li.ti.yaml.model.*
import scala.collection.{immutable, mutable}
import scala.reflect.ClassTag
import scala.util.{Failure, Success, Try}

/** Provides the YamlFormats for the most important Scala collections.
  */
trait CollectionFormats:

  /** Sequences the key/value `Try`s of a mapping. */
  private def mapTry2TryMap[K, V](mtt: mutable.Map[Try[K], Try[V]]): Try[Map[K, V]] =
    mtt.foldLeft[Try[Map[K, V]]](Try(Map.empty[K, V])): (acc: Try[Map[K, V]], cur: (Try[K], Try[V])) =>
      acc flatMap: map =>
        cur match
          case (Success(k), Success(v))     => Success(map + (k -> v))
          case (Failure(error), _)          => Failure(error)
          case (Success(k), Failure(error)) => Failure(error)

  /** Sequences `Try`s, failing on the first error. */
  private def seqTry2TrySeq[A](st: Seq[Try[A]]): Try[Seq[A]] =
    st.foldLeft[Try[Seq[A]]](Try(Seq.empty[A])): (acc: Try[Seq[A]], cur: Try[A]) =>
      acc flatMap: seq =>
        cur match
          case Failure(error) => Failure(error)
          case Success(v)     => Success(seq :+ v)

  /** §10.3: `List` as a `!!seq`. */
  given listFormat[A: YamlFormat]: YamlFormat[List[A]] with
    def write(list: List[A]): YamlNode = YamlSeq(list.map(_.toYaml))
    def read(value: YamlNode): Try[List[A]] = value match
      case YamlSeq(elements) =>
        seqTry2TrySeq(elements.map(_.as[A])).map(_.toList)
      case x => DeserializationFailure("Expected List as YamlSeq, but got " + x)

  /** §10.3: `Array` as a `!!seq`. */
  given arrayFormat[A: YamlFormat: ClassTag]: YamlFormat[Array[A]] with
    def write(array: Array[A]): YamlNode = YamlSeq(array.map(_.toYaml).toSeq)
    def read(value: YamlNode): Try[Array[A]] = value match
      case YamlSeq(elements) =>
        seqTry2TrySeq(elements.map(_.as[A])).map(_.toArray)
      case x => DeserializationFailure("Expected Array as YamlSeq, but got " + x)

  /** `Set` as a `!!set` (yaml.org type). */
  given setFormat[A: YamlFormat]: YamlFormat[Set[A]] with
    def write(set: Set[A]): YamlNode = YamlSet(set.map(_.toYaml))
    def read(value: YamlNode): Try[Set[A]] = value match
      case YamlSet(elements) =>
        elements
          .map(_.as[A])
          .foldLeft[Try[Set[A]]](Try(Set.empty[A])): (acc: Try[Set[A]], cur: Try[A]) =>
            acc flatMap: set =>
              cur match
                case Failure(error) => Failure(error)
                case Success(v)     => Success(set + v)
      case x => DeserializationFailure("Expected Set as YamlSet, but got " + x)

  /** §10.3: `Map` as a `!!map`. */
  given mapFormat[K: YamlFormat, V: YamlFormat]: YamlFormat[Map[K, V]] with
    def write(m: Map[K, V]): YamlNode =
      m match
        case mm: mutable.Map[K, V] @unchecked =>
          val om = mm.asInstanceOf[mutable.Map[K, V]]
          YamlMap(om.map { case (k, v) => k.toYaml -> v.toYaml })
        case _: immutable.Map[K, V] =>
          val om = mutable.Map[YamlNode, YamlNode]()
          om ++= m.map { case (k, v) => k.toYaml -> v.toYaml }
          YamlMap(om)
    def read(value: YamlNode): Try[Map[K, V]] = value match
      case x: YamlMapNode =>
        val mtt = x.map { case (k, v) => k.as[K] -> v.as[V] }
        mapTry2TryMap(mtt)
      case x => DeserializationFailure("Expected Map as YamlObject, but got " + x)

  import scala.collection.immutable as imm

  /** §10.3: immutable `Iterable` as a `!!seq`. */
  given immIterableFormat[T: YamlFormat]: YamlFormat[imm.Iterable[T]] =
    viaSeq[imm.Iterable[T], T](seq => imm.Iterable(seq*))

  /** §10.3: immutable `Seq` as a `!!seq`. */
  given immSeqFormat[T: YamlFormat]: YamlFormat[imm.Seq[T]] =
    viaSeq[imm.Seq[T], T](seq => imm.Seq(seq*))

  /** §10.3: immutable `IndexedSeq` as a `!!seq`. */
  given immIndexedSeqFormat[T: YamlFormat]: YamlFormat[imm.IndexedSeq[T]] =
    viaSeq[imm.IndexedSeq[T], T](seq => imm.IndexedSeq(seq*))

  /** §10.3: immutable `LinearSeq` as a `!!seq`. */
  given immLinearSeqFormat[T: YamlFormat]: YamlFormat[imm.LinearSeq[T]] =
    viaSeq[imm.LinearSeq[T], T](seq => imm.LinearSeq(seq*))

  /** §10.3: `Vector` as a `!!seq`. */
  given vectorFormat[T: YamlFormat]: YamlFormat[Vector[T]] =
    viaSeq[Vector[T], T](seq => Vector(seq*))

  import scala.collection.*

  /** §10.3: `Iterable` as a `!!seq`. */
  given iterableFormat[T: YamlFormat]: YamlFormat[Iterable[T]] =
    viaSeq[Iterable[T], T](seq => Iterable(seq*))

  /** §10.3: `Seq` as a `!!seq`. */
  given seqFormat[T: YamlFormat]: YamlFormat[Seq[T]] =
    viaSeq[Seq[T], T](seq => Seq(seq*))

  /** §10.3: `IndexedSeq` as a `!!seq`. */
  given indexedSeqFormat[T: YamlFormat]: YamlFormat[IndexedSeq[T]] =
    viaSeq[IndexedSeq[T], T](seq => IndexedSeq(seq*))

  /** §10.3: `LinearSeq` as a `!!seq`. */
  given linearSeqFormat[T: YamlFormat]: YamlFormat[LinearSeq[T]] =
    viaSeq[LinearSeq[T], T](seq => LinearSeq(seq*))

  /** A YamlFormat construction helper that creates a YamlFormat for an Iterable type I from a builder function Seq => I
    */
  def viaSeq[I <: Iterable[T], T: YamlFormat](f: immutable.Seq[T] => I): YamlFormat[I] = new YamlFormat[I]:
    def write(iterable: I): YamlNode = YamlSeq(iterable.map(_.toYaml).toSeq)
    def read(value: YamlNode) = value match
      case YamlSeq(elements) =>
        seqTry2TrySeq(elements.map(_.as[T])).map(s => f(s.toSeq))
      case x => DeserializationFailure("Expected Collection as YamlSeq, but got " + x)

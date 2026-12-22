package cua.li.ti.yaml.format

import cua.li.ti.yaml.model.{YamlMapNode, YamlNode, YamlNull}
import scala.annotation.implicitNotFound
import scala.deriving.Mirror
import scala.util.{NotGiven, Success, Try}

/** §10: reads (constructs) a Scala value of type A from a node. */
@implicitNotFound(msg = "Cannot find YamlReader or YamlFormat type class for ${A}")
trait YamlReader[A]:
  /** Constructs an A, or fails with a deserialization error. */
  def read(yaml: YamlNode): Try[A]

/** Reader helpers. */
object YamlReader:
  /** Lifts an explicit function into a reader. */
  def from[A](f: YamlNode => Try[A]): YamlReader[A] =
    new YamlReader[A]:
      def read(yaml: YamlNode) = f(yaml)

/** §10: writes (presents) a Scala value of type A as a node. */
@implicitNotFound(msg = "Cannot find YamlWriter or YamlFormat type class for ${A}")
trait YamlWriter[A]:
  /** Presents an A as a node. */
  def write(obj: A): YamlNode

/** Writer helpers. */
object YamlWriter:
  /** Lifts an explicit function into a writer. */
  def from[A](f: A => YamlNode): YamlWriter[A] =
    new YamlWriter[A]:
      def write(obj: A) = f(obj)

/** §10: both directions for type A (reader and writer). */
trait YamlFormat[A] extends YamlReader[A] with YamlWriter[A]

object YamlFormat:
  /** Entry point for a `derives YamlFormat` clause.
    *
    * It derives with the default protocol; a custom `DerivationConfig` (naming, aliases, null policy) needs `derived`
    * from the protocol instance instead.
    */
  inline def derived[A](using m: Mirror.Of[A], ng: NotGiven[A <:< YamlNode]): YamlFormat[A] =
    DefaultYamlProtocol.derived[A]

  extension [A](format: YamlFormat[A])
    /** Adapts both directions: reads as `A` and converts with `to`, writes `from(value)` as `A`. */
    def xmap[B](to: A => B)(from: B => A): YamlFormat[B] =
      new YamlFormat[B]:
        def write(value: B): YamlNode = format.write(from(value))
        def read(node: YamlNode): Try[B] = format.read(node).map(to)

    /** Like [[xmap]], but the read side can fail with a message (validated conversion). */
    def emap[B](to: A => Either[String, B])(from: B => A): YamlFormat[B] =
      new YamlFormat[B]:
        def write(value: B): YamlNode = format.write(from(value))
        def read(node: YamlNode): Try[B] = format
          .read(node)
          .flatMap: value =>
            to(value) match
              case Right(mapped) => Success(mapped)
              case Left(message) => DeserializationFailure(message)

    /** A null node reads as `default` instead of going through the format. */
    def orDefault(default: => A): YamlFormat[A] =
      new YamlFormat[A]:
        def write(value: A): YamlNode = format.write(value)
        def read(node: YamlNode): Try[A] = node match
          case YamlNull() => Success(default)
          case other      => format.read(other)

    /** A node that is not a mapping reads as `default` (the format handles mappings). */
    def defaultOnNonMapping(default: => A): YamlFormat[A] =
      new YamlFormat[A]:
        def write(value: A): YamlNode = format.write(value)
        def read(node: YamlNode): Try[A] = node match
          case _: YamlMapNode => format.read(node)
          case _              => Success(default)

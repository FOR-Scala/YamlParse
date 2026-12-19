package cua.li.ti.yaml.format

import cua.li.ti.yaml.model.YamlNode
import scala.annotation.implicitNotFound
import scala.util.Try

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

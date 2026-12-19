package cua.li.ti.yaml.format

import cua.li.ti.yaml.model.YamlNode

import scala.util.{Failure, Success}

/** Provides additional YamlFormats and helpers.
  */
trait LiftFormats:

  /** Identity format for nodes (§10). */
  given yamlNodeFormat: YamlFormat[YamlNode] with
    def write(value: YamlNode): YamlNode = value
    def read(value: YamlNode) = Success(value)

  /** Combines a reader and a wrapper into a format (§10). */
  def yamlFormat[A](reader: YamlReader[A], writer: YamlWriter[A]): YamlFormat[A] = new YamlFormat[A]:
    def write(obj: A): YamlNode = writer.write(obj)
    def read(value: YamlNode) = reader.read(value)

  /** Lifts a wrapper; reading is unsupported (§10). */
  def lift[A](writer: YamlWriter[A]): YamlFormat[A] = new YamlFormat[A]:
    def write(obj: A): YamlNode = writer.write(obj)
    def read(value: YamlNode) =
      Failure(new UnsupportedOperationException("YamlReader implementation missing"))

  /** Lifts a reader; wrapping is unsupported (§10). */
  def lift[A](reader: YamlReader[A]): YamlFormat[A] = new YamlFormat[A]:
    def write(obj: A): YamlNode =
      throw new UnsupportedOperationException("YamlWriter implementation missing")
    def read(value: YamlNode) = reader.read(value)

  /** Defers format construction, for (mutually) recursive types (§10). */
  def lazyFormat[A](format: => YamlFormat[A]): YamlFormat[A] = new YamlFormat[A]:
    lazy val delegate = format
    def write(x: A): YamlNode = delegate.write(x)
    def read(value: YamlNode) = delegate.read(value)

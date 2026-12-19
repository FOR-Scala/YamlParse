package cua.li.ti.yaml.format

import cua.li.ti.yaml.model.YamlNode

import scala.util.Try

/** Adds `toYaml` to any value with a writer. */
extension [A](value: A)
  /** §10: presents this value as a node. */
  def toYaml(using writer: YamlWriter[A]): YamlNode = writer.write(value)

/** Adds `as` to any node with a reader. */
extension (node: YamlNode)
  /** §10: constructs this node as an A with the given reader. */
  def as[A](using reader: YamlReader[A]): Try[A] = reader.read(node)

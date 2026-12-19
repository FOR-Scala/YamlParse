package cua.li.ti.yaml

import cua.li.ti.yaml.emit.NodeEmitter
import cua.li.ti.yaml.format.{DefaultYamlProtocol, DeserializationException, YamlReader}
import cua.li.ti.yaml.graph.Document
import cua.li.ti.yaml.parser.YamlParser
import cua.li.ti.yaml.model.YamlNode

/** Load/present facade built on the parser and the representation-graph emitter (§3.1: the load and dump processes).
  *
  * Composition (anchors, aliases and schema construction) already happens while parsing, so there is no separate
  * compose step here.
  */
object Yaml:

  import DefaultYamlProtocol.given

  // Loading
  /** §3.1: loads every document of a stream into constructed values. */
  def loadAll(input: String): Either[YamlError, Vector[YamlNode]] = YamlParser.parse(input)

  /** §3.1: loads the first document of a stream. */
  def loadOne(input: String): Either[YamlError, YamlNode] = YamlParser.parseDocument(input)

  /** §3.2.2: loads the representation graph of a stream (metadata preserved).
    *
    * With `FormatOptions.preserveComments` the comments of the supported positions are kept in the graph.
    */
  def loadNodes(input: String, options: FormatOptions = FormatOptions.default): Either[YamlError, Vector[Document]] =
    YamlParser.parseNodes(input, options)

  /** §9.2: parses a character sequence into its first document (the sequence is materialized, not consumed lazily). */
  def parse(chars: Seq[Char]): Either[YamlError, YamlNode] = YamlParser.parseDocument(chars.mkString)

  /** §10: constructs a Scala value from a composed node using a format. */
  def construct[A](value: YamlNode)(using reader: YamlReader[A]): Either[YamlError, A] =
    reader.read(value).toEither.left.map(t => YamlError.semantic(describe(t)))

  /** A read failure with its field path, when it has one. */
  private def describe(t: Throwable): String = t match
    case e: DeserializationException if e.fieldNames.nonEmpty =>
      s"${e.fieldNames.mkString(".")}: ${Option(e.getMessage).getOrElse(e.toString)}"
    case _ => Option(t.getMessage).getOrElse(t.toString)

  /** §3.1: parses YAML text and constructs a Scala value from it. */
  def load[A](input: String)(using reader: YamlReader[A]): Either[YamlError, A] =
    loadOne(input).flatMap(construct(_))

  /** §3.1: parse and construct a Scala value from a character sequence (materialized, not consumed lazily). */
  def load[A](chars: Seq[Char])(using reader: YamlReader[A]): Either[YamlError, A] =
    parse(chars).flatMap(construct(_))

  // Presenting
  /** §3.1: presents representation nodes as YAML text (styles preserved).
    *
    * Comments are re-emitted only when `options.preserveComments` is set; without it the output is the same as for a
    * graph parsed without comments.
    */
  def presentNodes(docs: Vector[Document], options: FormatOptions = FormatOptions.default): String =
    NodeEmitter.emitStream(docs, options)

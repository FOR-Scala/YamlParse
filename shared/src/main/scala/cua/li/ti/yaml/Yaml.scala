package cua.li.ti.yaml

import cua.li.ti.yaml.compose.MarkTable
import cua.li.ti.yaml.emit.{JsonEmitter, NodeEmitter}
import cua.li.ti.yaml.format.{DefaultYamlProtocol, DeserializationException, YamlReader, YamlWriter}
import cua.li.ti.yaml.graph.{
  AliasNode,
  CollectionStyle,
  Document,
  MappingNode,
  Node,
  ScalarNode,
  ScalarStyle,
  SequenceNode,
  StyleDefaults,
  StyleHint
}
import cua.li.ti.yaml.parser.YamlParser
import cua.li.ti.yaml.model.*

import java.io.{InputStream, Reader}
import java.util.Base64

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

  /** §5.2: parses a byte stream (UTF-8/UTF-16/UTF-32, auto-detected) into constructed documents. */
  def parseBytes(bytes: Array[Byte]): Either[YamlError, Vector[YamlNode]] = YamlParser.parseBytes(bytes)

  /** §10: constructs a Scala value from a composed node using a format.
    *
    * A read failure keeps its field path (fields, sequence indices and mapping keys) on the resulting [[YamlError]].
    */
  def construct[A](value: YamlNode)(using reader: YamlReader[A]): Either[YamlError, A] =
    reader
      .read(value)
      .toEither
      .left
      .map:
        case e: DeserializationException =>
          YamlError.semantic(Option(e.getMessage).getOrElse(e.toString), e.fieldNames)
        case t => YamlError.semantic(Option(t.getMessage).getOrElse(t.toString))

  /** §3.1: parses YAML text and constructs a Scala value from it.
    *
    * Construction failures carry both the field path and, when the parser captured it, the source mark of the failing
    * node (line/column with the offending line).
    */
  def load[A](input: String)(using reader: YamlReader[A]): Either[YamlError, A] =
    YamlParser
      .parseDocumentWithMarks(input)
      .flatMap: (node, marks) =>
        constructMarked(node, marks, input)

  /** §3.1: parse and construct a Scala value from a character sequence (materialized, not consumed lazily). */
  def load[A](chars: Seq[Char])(using reader: YamlReader[A]): Either[YamlError, A] =
    load(chars.mkString)

  /** §3.1: parses a byte stream and constructs its first document. */
  def load[A](bytes: Array[Byte])(using reader: YamlReader[A]): Either[YamlError, A] =
    val text = new String(bytes, YamlParser.detectEncoding(bytes))
    load(if text.startsWith("\uFEFF") then text.drop(1) else text)

  /** §3.1: reads and parses an input stream, then constructs its first document (the caller keeps ownership of the
    * stream).
    */
  def load[A](input: InputStream)(using reader: YamlReader[A]): Either[YamlError, A] =
    load(input.readAllBytes())

  /** §3.1: reads and parses a reader, then constructs its first document (the caller keeps ownership of the reader). */
  def load[A](input: Reader)(using reader: YamlReader[A]): Either[YamlError, A] =
    val buffer = new StringBuilder
    val chunk = new Array[Char](8192)
    var n = input.read(chunk)
    while n >= 0 do
      buffer.appendAll(chunk, 0, n)
      n = input.read(chunk)
    load(buffer.toString)

  /** Constructs from a marked parse: a failure keeps its path and gets the source mark of the failing node. */
  private def constructMarked[A](
      value: YamlNode,
      marks: MarkTable,
      input: String
  )(using reader: YamlReader[A]): Either[YamlError, A] =
    reader
      .read(value)
      .toEither
      .left
      .map:
        case e: DeserializationException =>
          val problem = Option(e.getMessage).getOrElse(e.toString)
          marks.atPath(value, e.fieldNames) match
            case Some(mark) => YamlError.at(mark.index, input, problem, e.fieldNames)
            case None       => YamlError.semantic(problem, e.fieldNames)
        case t => YamlError.semantic(Option(t.getMessage).getOrElse(t.toString))

  /** §3.1: like [[load]], but returns the value or throws the single well-formed [[YamlException]] (the `Try`-lifting
    * convenience for call sites that do not want to handle `Either` themselves).
    */
  def loadOrThrow[A](input: String)(using reader: YamlReader[A]): A =
    load[A](input) match
      case Right(value) => value
      case Left(error)  => throw YamlException(error)

  /** §3.1: like [[load]] for a character sequence, but returns the value or throws [[YamlException]]. */
  def loadOrThrow[A](chars: Seq[Char])(using reader: YamlReader[A]): A =
    load[A](chars) match
      case Right(value) => value
      case Left(error)  => throw YamlException(error)

  /** §3.1: like [[load]] for bytes, but returns the value or throws [[YamlException]]. */
  def loadOrThrow[A](bytes: Array[Byte])(using reader: YamlReader[A]): A =
    load[A](bytes) match
      case Right(value) => value
      case Left(error)  => throw YamlException(error)

  /** §3.1: like [[load]] for an input stream, but returns the value or throws [[YamlException]]. */
  def loadOrThrow[A](input: InputStream)(using reader: YamlReader[A]): A =
    load[A](input) match
      case Right(value) => value
      case Left(error)  => throw YamlException(error)

  /** §3.1: like [[load]] for a reader, but returns the value or throws [[YamlException]]. */
  def loadOrThrow[A](input: Reader)(using reader: YamlReader[A]): A =
    load[A](input) match
      case Right(value) => value
      case Left(error)  => throw YamlException(error)

  // Presenting
  /** §3.1: presents representation nodes as YAML text (styles preserved).
    *
    * Comments are re-emitted only when `options.preserveComments` is set; without it the output is the same as for a
    * graph parsed without comments.
    */
  def presentNodes(docs: Vector[Document], options: FormatOptions = FormatOptions.default): String =
    NodeEmitter.emitStream(docs, options)

  /** §3.1/§10: presents a value as YAML text, writing it with `writer` and emitting the resulting node.
    *
    * The default options quote ambiguous strings, so a written `String` reads back as a string.
    */
  def dump[A](value: A)(using
      writer: YamlWriter[A],
      options: FormatOptions = FormatOptions(styleDefaults = StyleDefaults.matchSnakeYaml)
  ): String =
    dumpNode(writer.write(value), options)

  /** §3.1: presents a constructed node as YAML text. */
  def dumpNode(
      value: YamlNode,
      options: FormatOptions = FormatOptions(styleDefaults = StyleDefaults.matchSnakeYaml)
  ): String =
    presentNodes(Vector(Document(graphOf(value))), options)

  /** Presents a constructed node as JSON text (double-quoted strings, flow collections only).
    *
    * `indent` is the number of spaces per nesting level; a non-positive value emits compact JSON.
    */
  def toJson(node: YamlNode, indent: Int = 2): Either[String, String] =
    JsonEmitter.emit(node, indent)

  /** Like [[toJson]] for a value with a writer. */
  def dumpJson[A](value: A, indent: Int = 2)(using writer: YamlWriter[A]): Either[String, String] =
    toJson(writer.write(value), indent)

  /** The yaml.org type tag with the standard prefix. */
  private def typeTag(name: String): Option[YamlTag] = Some(YamlVerbatimTag(s"tag:yaml.org,2002:$name"))

  /** A representation-graph node for a constructed value, choosing styles that preserve its type when re-read.
    *
    * The graph has no anchors for `YamlAlias`, so an alias only round-trips when the anchor is emitted separately.
    */
  private def graphOf(value: YamlNode): Node = value match
    case YamlStr(s)               => ScalarNode(s, ScalarStyle.Plain, hint = StyleHint.PreferPlain)
    case YamlInt(i)               => ScalarNode(i.toString, ScalarStyle.Plain)
    case YamlFloat(Right(v))      => ScalarNode(v.toString, ScalarStyle.Plain)
    case YamlFloat(Left(special)) => ScalarNode(special.toString, ScalarStyle.Plain)
    case YamlBool(b)              => ScalarNode(b.toString, ScalarStyle.Plain)
    case YamlNull()               => ScalarNode("null", ScalarStyle.Plain)
    case YamlTimestamp(z)         => ScalarNode(z.toOffsetDateTime.toString, ScalarStyle.Plain)
    case YamlBinary(bytes)        =>
      ScalarNode(Base64.getEncoder.encodeToString(bytes), ScalarStyle.Plain, tag = typeTag("binary"))
    case YamlSeq(items)     => SequenceNode(items.iterator.map(graphOf).toVector)
    case om: YamlOrderedMap =>
      SequenceNode(
        om.pairs.iterator.map { case (k, v) => MappingNode(Vector(graphOf(k) -> graphOf(v))): Node }.toVector,
        tag = typeTag("omap")
      )
    case m: YamlMapNode =>
      MappingNode(m.pairs.iterator.map { case (k, v) => graphOf(k) -> graphOf(v) }.toVector)
    case YamlPairs(values) =>
      SequenceNode(
        values.map(kv => MappingNode(Vector(graphOf(kv.key) -> graphOf(kv.value)))).toVector,
        tag = typeTag("pairs")
      )
    case YamlSet(values) =>
      MappingNode(
        values.iterator.map(v => graphOf(v) -> (ScalarNode("", ScalarStyle.Plain): Node)).toVector,
        tag = typeTag("set")
      )
    case YamlKeyValue(key, item) => MappingNode(Vector(graphOf(key) -> graphOf(item)))
    case YamlAlias(name)         => AliasNode(name)

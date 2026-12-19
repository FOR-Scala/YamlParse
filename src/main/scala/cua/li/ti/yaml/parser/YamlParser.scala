package cua.li.ti.yaml.parser

import cua.li.ti.yaml.compose.Composer
import cua.li.ti.yaml.event.Event
import cua.li.ti.yaml.graph.Document
import cua.li.ti.yaml.schema.{YamlSchema, YamlTypesSchema}
import cua.li.ti.yaml.model.YamlNode
import cua.li.ti.yaml.{FormatOptions, YamlError}

import fastparse.*

import java.nio.charset.{Charset, StandardCharsets}

/** Entry point for the YAML 1.2 parser.
  *
  * Input is materialized before parsing: the string (or byte) overloads take the whole stream at once.
  * Incremental/streaming parsing is out of scope.
  */
object YamlParser extends Streams:

  /** §9.2: runs the stream grammar and maps failures to a marked error. */
  private def run(input: String, options: FormatOptions): Either[YamlError, Vector[Document]] =
    given Session = Session(options)
    fastparse.parse(input, p => lYamlStream(Ctx.initial)(using summon[Session])(using p)) match
      case Parsed.Success(value, _) => Right(value)
      case failure: Parsed.Failure  =>
        Left(YamlError.at(failure.index, input, failure.trace().longAggregateMsg))

  /** Parses a stream into representation nodes (tags, anchors, styles, aliases).
    *
    * This is the metadata-rich representation model of [[cua.li.ti.yaml.graph]]: each document keeps its explicit
    * start/end markers and directive flag, and every node keeps its scalar/collection style, resolved tag URI and
    * anchor name; aliases are `AliasNode`s. Tag resolution and construction into the `YamlNode` AST happen later (see
    * [[parseWith]]).
    *
    * The whole input is materialized before parsing; incremental parsing is out of scope.
    *
    * With `FormatOptions.preserveComments` the comments of the supported positions are kept in the graph (see
    * [[cua.li.ti.yaml.graph.NodeComments]]).
    */
  def parseNodes(input: String, options: FormatOptions = FormatOptions.default): Either[YamlError, Vector[Document]] =
    run(input, options)

  /** Parses a stream and renders the yaml-test-suite event stream. */
  def events(input: String): Either[YamlError, Vector[String]] = run(input, FormatOptions.default).map(Event.stream)

  /** Parses and composes using an explicit schema. */
  def parseWith(schema: YamlSchema)(input: String): Either[YamlError, Vector[YamlNode]] =
    run(input, FormatOptions.default).flatMap(Composer.composeAll(_, schema).left.map(YamlError.semantic))

  /** Parses and composes using the default (Core + yaml.org types) schema. */
  def parse(input: String): Either[YamlError, Vector[YamlNode]] = parseWith(new YamlTypesSchema)(input)

  /** Parses a YAML stream that is expected to contain a single document. */
  def parseDocument(input: String): Either[YamlError, YamlNode] =
    parse(input).flatMap(_.headOption.toRight(YamlError.semantic("empty YAML stream")))

  /** §5.2: encoding detection from BOM / leading bytes.
    *
    * Without a BOM this follows the spec's first-character table: the zero-byte positions identify UTF-32/16, and the
    * remaining bytes must be non-zero where the table says so (otherwise the stream is treated as UTF-8).
    */
  def detectEncoding(bytes: Array[Byte]): Charset =
    /** Reads one byte, or -1 past the end. */
    def at(i: Int): Int = if i < bytes.length then bytes(i) & 0xff else -1
    (at(0), at(1), at(2), at(3)) match
      case (0x00, 0x00, 0xfe, 0xff) => StandardCharsets.UTF_32BE
      case (0xff, 0xfe, 0x00, 0x00) => StandardCharsets.UTF_32LE
      case (0xfe, 0xff, _, _)       => StandardCharsets.UTF_16BE
      case (0xff, 0xfe, _, _)       => StandardCharsets.UTF_16LE
      case (0xef, 0xbb, 0xbf, _)    => StandardCharsets.UTF_8
      case (0x00, 0x00, 0x00, _)    => StandardCharsets.UTF_32BE
      case (0x00, _, 0x00, _)       => StandardCharsets.UTF_16BE
      case (_, 0x00, 0x00, 0x00)    => StandardCharsets.UTF_32LE
      case (_, 0x00, _, 0x00)       => StandardCharsets.UTF_16LE
      case _                        => StandardCharsets.UTF_8

  /** Parses a byte stream in UTF-8/UTF-16/UTF-32 (auto-detected), stripping a leading BOM (§5.2). */
  def parseBytes(bytes: Array[Byte]): Either[YamlError, Vector[YamlNode]] =
    val text = new String(bytes, detectEncoding(bytes))
    parse(if text.startsWith("\uFEFF") then text.drop(1) else text)

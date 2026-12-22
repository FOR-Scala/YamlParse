package cua.li.ti.yaml.parser

import cua.li.ti.yaml.compose.{Composer, MarkTable}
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
    run(input, FormatOptions.default).flatMap:
      Composer.composeAll(_, schema).left.map(problem => YamlError.semantic(problem))

  /** Parses and composes using the default (Core + yaml.org types) schema. */
  def parse(input: String): Either[YamlError, Vector[YamlNode]] = parseWith(new YamlTypesSchema)(input)

  /** Parses strict-JSON input through a JSON fast path, falling back to the full YAML parser otherwise.
    *
    * JSON is a subset of YAML, so the result is the same as [[parse]]; the fast path only skips the general grammar
    * when the input is JSON-shaped (collection root, no tabs in whitespace).
    */
  def parseFast(input: String): Either[YamlError, Vector[YamlNode]] =
    JsonFastParser.parse(input) match
      case Some(nodes) => Right(nodes)
      case None        => parse(input)

  /** Parses a YAML stream that is expected to contain a single document. */
  def parseDocument(input: String): Either[YamlError, YamlNode] =
    parse(input).flatMap(_.headOption.toRight(YamlError.semantic("empty YAML stream")))

  /** Parses and composes, also returning the source mark of each constructed node. */
  private[yaml] def parseWithMarks(input: String): Either[YamlError, (Vector[YamlNode], MarkTable)] =
    run(input, FormatOptions.default).flatMap:
      Composer.composeAllWithMarks(_, new YamlTypesSchema).left.map(problem => YamlError.semantic(problem))

  /** Parses and composes a single document, keeping the source marks. */
  private[yaml] def parseDocumentWithMarks(input: String): Either[YamlError, (YamlNode, MarkTable)] =
    parseWithMarks(input).flatMap: (documents, marks) =>
      documents.headOption.toRight(YamlError.semantic("empty YAML stream")).map(_ -> marks)

  /** §5.2: encoding detection from BOM / leading bytes.
    *
    * Without a BOM this follows the spec's first-character table: the zero-byte positions identify UTF-32/16, and the
    * remaining bytes must be non-zero where the table says so (otherwise the stream is treated as UTF-8).
    */
  def detectEncoding(bytes: Array[Byte]): Charset =
    encoding(bytes) match
      case Encoding.Utf32Be => utf32Charset("UTF-32BE")
      case Encoding.Utf32Le => utf32Charset("UTF-32LE")
      case other            => other.charset

  /** The encoding of a byte stream. UTF-32 is decoded by hand: not every platform ships its charset (Scala.js has no
    * UTF-32), so it is never looked up eagerly.
    */
  private enum Encoding(val charset: Charset):
    case Utf8 extends Encoding(StandardCharsets.UTF_8)
    case Utf16Be extends Encoding(StandardCharsets.UTF_16BE)
    case Utf16Le extends Encoding(StandardCharsets.UTF_16LE)
    case Utf32Be extends Encoding(StandardCharsets.UTF_8) // charset only as a placeholder for the fallback
    case Utf32Le extends Encoding(StandardCharsets.UTF_8)

  /** The UTF-32 charset when the platform provides it, UTF-8 otherwise (see [[parseBytes]] for real UTF-32 decoding).
    */
  private def utf32Charset(name: String): Charset =
    try Charset.forName(name)
    catch case _: Exception => StandardCharsets.UTF_8

  private def encoding(bytes: Array[Byte]): Encoding =
    /** Reads one byte, or -1 past the end. */
    def at(i: Int): Int = if i < bytes.length then bytes(i) & 0xff else -1
    (at(0), at(1), at(2), at(3)) match
      case (0x00, 0x00, 0xfe, 0xff) => Encoding.Utf32Be
      case (0xff, 0xfe, 0x00, 0x00) => Encoding.Utf32Le
      case (0xfe, 0xff, _, _)       => Encoding.Utf16Be
      case (0xff, 0xfe, _, _)       => Encoding.Utf16Le
      case (0xef, 0xbb, 0xbf, _)    => Encoding.Utf8
      case (0x00, 0x00, 0x00, _)    => Encoding.Utf32Be
      case (0x00, _, 0x00, _)       => Encoding.Utf16Be
      case (_, 0x00, 0x00, 0x00)    => Encoding.Utf32Le
      case (_, 0x00, _, 0x00)       => Encoding.Utf16Le
      case _                        => Encoding.Utf8

  /** Parses a byte stream in UTF-8/UTF-16/UTF-32 (auto-detected), stripping a leading BOM (§5.2). */
  def parseBytes(bytes: Array[Byte]): Either[YamlError, Vector[YamlNode]] =
    val text = encoding(bytes) match
      case Encoding.Utf32Be => decodeUtf32(bytes, bigEndian = true)
      case Encoding.Utf32Le => decodeUtf32(bytes, bigEndian = false)
      case other            => new String(bytes, other.charset)
    parse(if text.startsWith("\uFEFF") then text.drop(1) else text)

  /** Decodes UTF-32 bytes (the BOM, when present, stays as a leading U+FEFF). */
  private def decodeUtf32(bytes: Array[Byte], bigEndian: Boolean): String =
    val text = new StringBuilder(bytes.length / 4)
    var i = 0
    while i + 3 < bytes.length do
      val b0 = bytes(i) & 0xff
      val b1 = bytes(i + 1) & 0xff
      val b2 = bytes(i + 2) & 0xff
      val b3 = bytes(i + 3) & 0xff
      val codePoint =
        if bigEndian then (b0 << 24) | (b1 << 16) | (b2 << 8) | b3
        else (b3 << 24) | (b2 << 16) | (b1 << 8) | b0
      if Character.isValidCodePoint(codePoint) then text.append(new String(Character.toChars(codePoint)))
      else text.append('\uFFFD')
      i += 4
    text.toString

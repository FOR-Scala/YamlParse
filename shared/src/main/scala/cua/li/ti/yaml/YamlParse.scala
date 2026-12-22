package cua.li.ti.yaml

import cua.li.ti.yaml.graph.*
import cua.li.ti.yaml.model.*

import scala.collection.mutable

/** Test and debugging helpers for the load/present round trip.
  *
  * `diff` compares two constructed ASTs and reports every difference with its path (`a.b[2].c`), `assertRoundTrip`
  * checks that re-parsing printed text yields the same documents as the original text.
  */
object YamlParse:

  /** A readable structural difference between two constructed ASTs, or `None` when they are equal. */
  def diff(first: YamlNode, second: YamlNode): Option[String] =
    val out = List.newBuilder[String]
    diffNode("", first, second, out)
    val lines = out.result()
    if lines.isEmpty then None else Some(lines.mkString("\n"))

  /** A readable difference between two document streams, or `None` when they are equal. */
  def diff(first: Vector[YamlNode], second: Vector[YamlNode]): Option[String] =
    val out = List.newBuilder[String]
    if first.length != second.length then out += s"document count: expected ${first.length}, got ${second.length}"
    first
      .zip(second)
      .zipWithIndex
      .foreach: (pair, index) =>
        diffNode(s"document[$index]", pair._1, pair._2, out)
    val lines = out.result()
    if lines.isEmpty then None else Some(lines.mkString("\n"))

  /** Asserts that `printed` parses to the same documents as `original`; the assertion message carries the diff. */
  def assertRoundTrip(original: String, printed: String): Unit =
    (Yaml.loadAll(original), Yaml.loadAll(printed)) match
      case (Right(expected), Right(actual)) =>
        diff(expected, actual).foreach: difference =>
          throw new AssertionError(s"round trip changed the documents:\n$difference\n--- printed ---\n$printed")
      case (Left(error), _) => throw new AssertionError(s"the original does not parse: $error")
      case (_, Left(error)) => throw new AssertionError(s"the printed text does not parse: $error")

  /** A readable difference between two representation graphs: values, styles, tags, anchors and comments. */
  def diffGraph(first: Vector[Document], second: Vector[Document]): Option[String] =
    val out = List.newBuilder[String]
    if first.length != second.length then out += s"document count: expected ${first.length}, got ${second.length}"
    first
      .zip(second)
      .zipWithIndex
      .foreach: (pair, index) =>
        diffDocument(s"document[$index]", pair._1, pair._2, out)
    val lines = out.result()
    if lines.isEmpty then None else Some(lines.mkString("\n"))

  /** Asserts that `printed` parses to the same representation graph as `original` (presentation included).
    *
    * Comments are compared, so `preserveComments` is on by default.
    */
  def assertRoundTripGraph(
      original: String,
      printed: String,
      options: FormatOptions = FormatOptions.preserveComments
  ): Unit =
    (Yaml.loadNodes(original, options), Yaml.loadNodes(printed, options)) match
      case (Right(expected), Right(actual)) =>
        diffGraph(expected, actual).foreach: difference =>
          throw new AssertionError(
            s"round trip changed the representation graph:\n$difference\n--- printed ---\n$printed"
          )
      case (Left(error), _) => throw new AssertionError(s"the original does not parse: $error")
      case (_, Left(error)) => throw new AssertionError(s"the printed text does not parse: $error")

  // ---- Structural diff ------------------------------------------------------

  private def diffNode(
      path: String,
      first: YamlNode,
      second: YamlNode,
      out: mutable.Builder[String, List[String]]
  ): Unit =
    (first, second) match
      case (a: YamlMapNode, b: YamlMapNode) if a.getClass == b.getClass =>
        a.pairs.foreach: (key, value) =>
          b.pairs.get(key) match
            case Some(other) => diffNode(keyPath(path, key), value, other, out)
            case None        =>
              out += s"${keyPath(path, key)}: missing in the second document (first has ${summary(value)})"
        b.pairs.foreach: (key, value) =>
          if !a.pairs.contains(key) then
            out += s"${keyPath(path, key)}: only in the second document (${summary(value)})"
      case (YamlSeq(xs), YamlSeq(ys)) =>
        if xs.length != ys.length then out += s"$path: expected a sequence of ${xs.length}, got ${ys.length}"
        xs.zip(ys)
          .zipWithIndex
          .foreach: (pair, index) =>
            diffNode(s"$path[$index]", pair._1, pair._2, out)
      case (YamlPairs(xs), YamlPairs(ys)) =>
        if xs.length != ys.length then out += s"$path: expected ${xs.length} pairs, got ${ys.length}"
        xs.zip(ys)
          .zipWithIndex
          .foreach: (pair, index) =>
            diffNode(s"$path[$index].key", pair._1.key, pair._2.key, out)
            diffNode(s"$path[$index].value", pair._1.value, pair._2.value, out)
      case (YamlSet(xs), YamlSet(ys)) =>
        (xs -- ys).foreach(value => out += s"$path: missing in the second document (first has ${summary(value)})")
        (ys -- xs).foreach(value => out += s"$path: only in the second document (${summary(value)})")
      case _ =>
        if first != second then
          val where = if path.isEmpty then "<root>" else path
          out += s"$where: expected ${summary(first)}, got ${summary(second)}"

  private def keyPath(path: String, key: YamlNode): String = key match
    case YamlStr(name) => if path.isEmpty then name else s"$path.$name"
    case other         => s"$path[$other]"

  private def summary(node: YamlNode): String =
    val text = node.toString
    if text.length <= 120 then text else text.take(117) + "..."

  // ---- Representation-graph diff --------------------------------------------

  private def diffDocument(
      path: String,
      first: Document,
      second: Document,
      out: mutable.Builder[String, List[String]]
  ): Unit =
    if first.explicitStart != second.explicitStart then
      out += s"$path.explicitStart: expected ${first.explicitStart}, got ${second.explicitStart}"
    if first.explicitEnd != second.explicitEnd then
      out += s"$path.explicitEnd: expected ${first.explicitEnd}, got ${second.explicitEnd}"
    if first.hasDirectives != second.hasDirectives then
      out += s"$path.hasDirectives: expected ${first.hasDirectives}, got ${second.hasDirectives}"
    diffCommentLines(s"$path.leadingComments", first.leadingComments, second.leadingComments, out)
    diffGraphNode(path, first.node, second.node, out)
    diffCommentLines(s"$path.trailingComments", first.trailingComments, second.trailingComments, out)

  private def diffGraphNode(
      path: String,
      first: Node,
      second: Node,
      out: mutable.Builder[String, List[String]]
  ): Unit =
    (first, second) match
      case (a: ScalarNode, b: ScalarNode) =>
        if a.value != b.value then out += s"$path.value: expected ${quote(a.value)}, got ${quote(b.value)}"
        if a.style != b.style then out += s"$path.style: expected ${a.style}, got ${b.style}"
        diffProperties(path, a, b, out)
        diffComments(path, a.comments, b.comments, out)
      case (a: SequenceNode, b: SequenceNode) =>
        if a.style != b.style then out += s"$path.style: expected ${a.style}, got ${b.style}"
        diffProperties(path, a, b, out)
        diffComments(path, a.comments, b.comments, out)
        if a.items.length != b.items.length then
          out += s"$path: expected ${a.items.length} items, got ${b.items.length}"
        a.items
          .zip(b.items)
          .zipWithIndex
          .foreach: (pair, index) =>
            diffGraphNode(s"$path[$index]", pair._1, pair._2, out)
      case (a: MappingNode, b: MappingNode) =>
        if a.style != b.style then out += s"$path.style: expected ${a.style}, got ${b.style}"
        diffProperties(path, a, b, out)
        diffComments(path, a.comments, b.comments, out)
        if a.entries.length != b.entries.length then
          out += s"$path: expected ${a.entries.length} entries, got ${b.entries.length}"
        a.entries
          .zip(b.entries)
          .zipWithIndex
          .foreach: (pair, index) =>
            diffGraphNode(s"$path[$index].key", pair._1._1, pair._2._1, out)
            diffGraphNode(s"$path[$index].value", pair._1._2, pair._2._2, out)
      case (a: AliasNode, b: AliasNode) =>
        if a.name != b.name then out += s"$path.name: expected ${a.name}, got ${b.name}"
        diffComments(path, a.comments, b.comments, out)
      case _ =>
        out += s"$path: expected ${describeNode(first)}, got ${describeNode(second)}"

  private def diffProperties(
      path: String,
      first: Node,
      second: Node,
      out: mutable.Builder[String, List[String]]
  ): Unit =
    if first.tag != second.tag then out += s"$path.tag: expected ${first.tag}, got ${second.tag}"
    if first.anchor != second.anchor then out += s"$path.anchor: expected ${first.anchor}, got ${second.anchor}"

  private def diffComments(
      path: String,
      first: NodeComments,
      second: NodeComments,
      out: mutable.Builder[String, List[String]]
  ): Unit =
    diffCommentLines(s"$path.leadingComments", first.leading, second.leading, out)
    if first.inline != second.inline then out += s"$path.inlineComment: expected ${first.inline}, got ${second.inline}"
    diffCommentLines(s"$path.trailingComments", first.trailing, second.trailing, out)

  private def diffCommentLines(
      path: String,
      first: Vector[Comment],
      second: Vector[Comment],
      out: mutable.Builder[String, List[String]]
  ): Unit =
    if first.length != second.length then out += s"$path: expected ${first.length} comments, got ${second.length}"
    first
      .zip(second)
      .zipWithIndex
      .foreach: (pair, index) =>
        if pair._1 != pair._2 then out += s"$path[$index]: expected '${pair._1}', got '${pair._2}'"

  private def describeNode(node: Node): String =
    val text = node match
      case ScalarNode(value, style, _, _, _, _, _)    => s"scalar($style) ${quote(value)}"
      case SequenceNode(items, style, _, _, _, _, _)  => s"sequence($style, ${items.length})"
      case MappingNode(entries, style, _, _, _, _, _) => s"mapping($style, ${entries.length})"
      case AliasNode(name, _, _)                      => s"alias($name)"
    if text.length <= 120 then text else text.take(117) + "..."

  private def quote(text: String): String =
    if text.length <= 60 then "'" + text + "'" else "'" + text.take(57) + "...'"

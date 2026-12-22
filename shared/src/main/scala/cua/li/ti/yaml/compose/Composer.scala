package cua.li.ti.yaml.compose

import cua.li.ti.yaml.graph.*
import cua.li.ti.yaml.schema.YamlSchema
import cua.li.ti.yaml.model.{YamlAlias, YamlMap, YamlMapNode, YamlNode, YamlSeq, YamlStr}

import scala.collection.mutable

/** Source marks of the constructed nodes, by identity.
  *
  * Two equal scalars written at different places are different instances, so identity (not value equality) is what maps
  * a node back to its position. A field path (`arranjo.perguntas[2]`) is navigated through the AST to find the deepest
  * node that has a mark.
  */
private[yaml] final class MarkTable(private val marks: java.util.IdentityHashMap[YamlNode, Mark]):

  /** The mark of a node, if the parser captured one. */
  def get(node: YamlNode): Option[Mark] = Option(marks.get(node))

  /** The deepest mark along a field path from `root` (falls back to the deepest ancestor with a mark). */
  def atPath(root: YamlNode, path: List[String]): Option[Mark] =
    var current = root
    var deepest = get(root)
    var remaining = path
    var go = true
    while go && remaining.nonEmpty do
      val segment = remaining.head
      remaining = remaining.tail
      next(current, segment) match
        case Some(node) =>
          current = node
          get(node).foreach(mark => deepest = Some(mark))
        case None => go = false
    deepest

  /** The child of a node for one path segment (`field`, `[index]` or `[key]`). */
  private def next(node: YamlNode, segment: String): Option[YamlNode] =
    if segment.startsWith("[") && segment.endsWith("]") then
      val inner = segment.substring(1, segment.length - 1)
      node match
        case YamlSeq(values)  => inner.toIntOption.flatMap(values.lift)
        case map: YamlMapNode =>
          map.pairs.collectFirst { case (key, value) if MarkTable.keyText(key) == inner => value }
        case _ => None
    else
      node match
        case map: YamlMapNode => map.pairs.collectFirst { case (YamlStr(key), value) if key == segment => value }
        case _                => None

private object MarkTable:

  /** The textual form of a mapping key, the same one the formats use in paths. */
  def keyText(key: YamlNode): String = key match
    case YamlStr(text) => text
    case other         => other.toString

  /** An empty table (for construction without a parse graph). */
  val empty: MarkTable = MarkTable(new java.util.IdentityHashMap[YamlNode, Mark]())

/** Composes representation nodes into the YamlNode representation graph: resolves aliases through anchors, detects
  * unidentified aliases and builds nodes with the selected schema.
  */
object Composer:

  /** §3.2.2: composes every document of a stream into the representation graph. */
  def composeAll(docs: Vector[Document], schema: YamlSchema): Either[String, Vector[YamlNode]] =
    composeAllWithMarks(docs, schema).map(_._1)

  /** §3.2.2: composes every document, also returning the source mark of each constructed node. */
  private[yaml] def composeAllWithMarks(
      docs: Vector[Document],
      schema: YamlSchema
  ): Either[String, (Vector[YamlNode], MarkTable)] =
    val marks = new java.util.IdentityHashMap[YamlNode, Mark]()
    val table = MarkTable(marks)
    val nodes = Vector.newBuilder[YamlNode]
    var failure: String = null
    val iterator = docs.iterator
    while failure == null && iterator.hasNext do
      schema.reset()
      new ComposeRun(schema, marks).node(iterator.next().node) match
        case Right(value) => nodes += value
        case Left(error)  => failure = error
    if failure != null then Left(failure) else Right((nodes.result(), table))

  /** §3.2.2 / §10: composes one document, resolving tags through the schema. */
  def compose(doc: Document, schema: YamlSchema): Either[String, YamlNode] =
    composeAllWithMarks(Vector(doc), schema).map(_._1.head)

private final class ComposeRun(schema: YamlSchema, marks: java.util.IdentityHashMap[YamlNode, Mark]):
  private val anchors = mutable.Map.empty[String, YamlNode]
  private val inProgress = mutable.Set.empty[String]

  /** Records the source mark of a constructed node. */
  private def record(node: YamlNode, mark: Option[Mark]): YamlNode =
    mark.foreach(marks.put(node, _))
    node

  /** Recursively resolves a representation node: aliases (§7.1) are looked up in the anchor table and collections are
    * constructed by the schema (§10).
    */
  def node(n: Node): Either[String, YamlNode] = n match
    case AliasNode(name, _, mark) =>
      anchors.get(name) match
        case Some(value) => Right(value)
        // A self-reference cannot be represented by the immutable AST:
        // keep it as an alias (partial representation) instead of looping.
        case None if inProgress.contains(name) => Right(record(YamlAlias(name), mark))
        case None                              => Left(s"unidentified alias '*$name'")

    case s: ScalarNode =>
      schema
        .constructScalar(s.value, s.style, s.tag)
        .map: constructed =>
          s.anchor.foreach(a => anchors.put(a, constructed))
          record(constructed, s.mark)

    case s: SequenceNode =>
      // A mapping can pre-register a mutable placeholder and fill it later, so
      // a self-alias inside it resolves to the mapping itself. An immutable
      // YamlSeq has no such placeholder: a self-alias seen while the items are
      // built degrades to YamlAlias (a partial representation, see the alias
      // case above).
      s.anchor.foreach(inProgress += _)
      val items = Vector.newBuilder[YamlNode]
      var failure: String = null
      val iterator = s.items.iterator
      while failure == null && iterator.hasNext do
        node(iterator.next()) match
          case Right(value) => items += value
          case Left(err)    => failure = err
      val parsed = if failure == null then Right(items.result()) else Left(failure)
      val result = parsed.flatMap(schema.constructSequence(_, s.tag))
      s.anchor.foreach: a =>
        inProgress -= a
        result.foreach(anchors.put(a, _))
      result.map(record(_, s.mark))

    case m: MappingNode =>
      val placeholder = m.anchor.map(_ => YamlMap(mutable.LinkedHashMap.empty[YamlNode, YamlNode]))
      (m.anchor, placeholder) match
        case (Some(name), Some(ph)) => anchors.put(name, record(ph, m.mark))
        case _                      => ()
      m.anchor.foreach(inProgress += _)
      val entries = Vector.newBuilder[(YamlNode, YamlNode)]
      var failure: String = null
      val iterator = m.entries.iterator
      while failure == null && iterator.hasNext do
        val (k, v) = iterator.next()
        node(k) match
          case Left(err) => failure = err
          case Right(ck) =>
            node(v) match
              case Left(err) => failure = err
              case Right(cv) => entries += ((ck, cv))
      val parsed = if failure == null then Right(entries.result()) else Left(failure)
      val result = parsed.flatMap(schema.constructMapping(_, m.tag))
      m.anchor.foreach(inProgress -= _)
      (result, placeholder) match
        case (Right(constructed: YamlMapNode), Some(ph)) =>
          ph.pairs ++= constructed.pairs
          anchors.put(m.anchor.get, ph)
          Right(ph)
        case (Right(other), _) =>
          m.anchor.foreach(anchors.put(_, other))
          Right(record(other, m.mark))
        case (Left(err), _) =>
          m.anchor.foreach(anchors.remove)
          Left(err)

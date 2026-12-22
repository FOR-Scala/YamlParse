package cua.li.ti.yaml.graph

import cua.li.ti.yaml.model.YamlTag

/** A source position of a node: a 0-based character index in the parsed input.
  *
  * The index is converted to a 1-based line/column (with the offending line) only when an error is rendered.
  */
final case class Mark(index: Int)

/** A node of the representation graph (§3.2.2) as produced by the parser, before tag resolution and construction. It
  * keeps the presentation metadata that the constructed AST discards: tag properties (§6.9.1), anchor names (§6.9.2),
  * scalar/collection styles (§7, §8), alias nodes (§7.1) and, when requested, comments (§6.6).
  */
sealed trait Node:
  /** The explicit tag property, if any (§6.9.1). */
  def tag: Option[YamlTag]

  /** The anchor property, if any (§6.9.2). */
  def anchor: Option[String]

  /** The emitter preference for this node, on top of its style. */
  def hint: StyleHint

  /** The source position of the node, when the parser captured one. */
  def mark: Option[Mark]

  /** Attaches tag/anchor properties parsed by `c-ns-properties` (§6.9). */
  def withProperties(tag: Option[YamlTag], anchor: Option[String]): Node

  /** Attaches a source mark, keeping an inner (more precise) one. */
  def withMark(mark: Option[Mark]): Node

  /** The preserved comments attached to this node (§6.6). */
  def comments: NodeComments

  /** Replaces the preserved comments. */
  def withComments(comments: NodeComments): Node

/** A scalar node (§7.3). */
final case class ScalarNode(
    value: String,
    style: ScalarStyle = ScalarStyle.Plain,
    tag: Option[YamlTag] = None,
    anchor: Option[String] = None,
    comments: NodeComments = NodeComments.empty,
    hint: StyleHint = StyleHint.Automatic,
    mark: Option[Mark] = None
) extends Node:
  def withProperties(t: Option[YamlTag], a: Option[String]): Node =
    copy(tag = t.orElse(tag), anchor = a.orElse(anchor))
  def withMark(m: Option[Mark]): Node = if mark.isDefined then this else copy(mark = m)
  def withComments(c: NodeComments): Node = copy(comments = c)

/** A sequence node (§7.4.1 flow, §8.2.1 block). */
final case class SequenceNode(
    items: Vector[Node],
    style: CollectionStyle = CollectionStyle.Block,
    tag: Option[YamlTag] = None,
    anchor: Option[String] = None,
    comments: NodeComments = NodeComments.empty,
    hint: StyleHint = StyleHint.Automatic,
    mark: Option[Mark] = None
) extends Node:
  def withProperties(t: Option[YamlTag], a: Option[String]): Node =
    copy(tag = t.orElse(tag), anchor = a.orElse(anchor))
  def withMark(m: Option[Mark]): Node = if mark.isDefined then this else copy(mark = m)
  def withComments(c: NodeComments): Node = copy(comments = c)

/** A mapping node (§7.4.2 flow, §8.2.2 block). */
final case class MappingNode(
    entries: Vector[(Node, Node)],
    style: CollectionStyle = CollectionStyle.Block,
    tag: Option[YamlTag] = None,
    anchor: Option[String] = None,
    comments: NodeComments = NodeComments.empty,
    hint: StyleHint = StyleHint.Automatic,
    mark: Option[Mark] = None
) extends Node:
  def withProperties(t: Option[YamlTag], a: Option[String]): Node =
    copy(tag = t.orElse(tag), anchor = a.orElse(anchor))
  def withMark(m: Option[Mark]): Node = if mark.isDefined then this else copy(mark = m)
  def withComments(c: NodeComments): Node = copy(comments = c)

/** An alias node referring to a previous anchor (§7.1). */
final case class AliasNode(
    name: String,
    comments: NodeComments = NodeComments.empty,
    mark: Option[Mark] = None
) extends Node:
  def tag: Option[YamlTag] = None
  def anchor: Option[String] = None
  def hint: StyleHint = StyleHint.Automatic
  def withProperties(t: Option[YamlTag], a: Option[String]): Node = this
  def withMark(m: Option[Mark]): Node = if mark.isDefined then this else copy(mark = m)
  def withComments(c: NodeComments): Node = copy(comments = c)

object Node:
  /** A scalar with an optional style decision: by default the emitter decides (numbers, booleans, plain text). */
  def scalar(
      value: String,
      style: ScalarStyle = ScalarStyle.Plain,
      hint: StyleHint = StyleHint.Automatic,
      tag: Option[YamlTag] = None
  ): ScalarNode =
    ScalarNode(value, style, tag = tag, hint = hint)

  /** A text scalar: the emitter decides the style, quoting what would read back as non-text. */
  def text(value: String): ScalarNode =
    ScalarNode(value, ScalarStyle.Plain, hint = StyleHint.PreferPlain)

  /** A text scalar preferring a folded block, quoted when folding would not round-trip. */
  def foldedText(value: String): ScalarNode =
    ScalarNode(value, ScalarStyle.Plain, hint = StyleHint.PreferFolded)

  /** A block mapping from text keys. */
  def mapping(entries: (String, Node)*): MappingNode =
    MappingNode(entries.toVector.map((key, value) => text(key) -> value))

  /** A block sequence. */
  def sequence(items: Node*): SequenceNode =
    SequenceNode(items.toVector)

  /** A flow sequence. */
  def flowSequence(items: Node*): SequenceNode =
    SequenceNode(items.toVector, CollectionStyle.Flow)

  /** The subtree without source marks, for structural comparisons (marks depend on positions in the source). */
  def stripMarks(node: Node): Node = node match
    case s: ScalarNode   => s.copy(mark = None)
    case a: AliasNode    => a.copy(mark = None)
    case s: SequenceNode => s.copy(items = s.items.map(stripMarks), mark = None)
    case m: MappingNode  => m.copy(entries = m.entries.map((k, v) => (stripMarks(k), stripMarks(v))), mark = None)

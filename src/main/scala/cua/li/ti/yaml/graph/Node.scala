package cua.li.ti.yaml.graph

import cua.li.ti.yaml.model.YamlTag

/** A node of the representation graph (§3.2.2) as produced by the parser, before tag resolution and construction. It
  * keeps the presentation metadata that the constructed AST discards: tag properties (§6.9.1), anchor names (§6.9.2),
  * scalar/collection styles (§7, §8), alias nodes (§7.1) and, when requested, comments (§6.6).
  */
sealed trait Node:
  /** The explicit tag property, if any (§6.9.1). */
  def tag: Option[YamlTag]

  /** The anchor property, if any (§6.9.2). */
  def anchor: Option[String]

  /** Attaches tag/anchor properties parsed by `c-ns-properties` (§6.9). */
  def withProperties(tag: Option[YamlTag], anchor: Option[String]): Node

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
    comments: NodeComments = NodeComments.empty
) extends Node:
  def withProperties(t: Option[YamlTag], a: Option[String]): Node =
    copy(tag = t.orElse(tag), anchor = a.orElse(anchor))
  def withComments(c: NodeComments): Node = copy(comments = c)

/** A sequence node (§7.4.1 flow, §8.2.1 block). */
final case class SequenceNode(
    items: Vector[Node],
    style: CollectionStyle = CollectionStyle.Block,
    tag: Option[YamlTag] = None,
    anchor: Option[String] = None,
    comments: NodeComments = NodeComments.empty
) extends Node:
  def withProperties(t: Option[YamlTag], a: Option[String]): Node =
    copy(tag = t.orElse(tag), anchor = a.orElse(anchor))
  def withComments(c: NodeComments): Node = copy(comments = c)

/** A mapping node (§7.4.2 flow, §8.2.2 block). */
final case class MappingNode(
    entries: Vector[(Node, Node)],
    style: CollectionStyle = CollectionStyle.Block,
    tag: Option[YamlTag] = None,
    anchor: Option[String] = None,
    comments: NodeComments = NodeComments.empty
) extends Node:
  def withProperties(t: Option[YamlTag], a: Option[String]): Node =
    copy(tag = t.orElse(tag), anchor = a.orElse(anchor))
  def withComments(c: NodeComments): Node = copy(comments = c)

/** An alias node referring to a previous anchor (§7.1). */
final case class AliasNode(
    name: String,
    comments: NodeComments = NodeComments.empty
) extends Node:
  def tag: Option[YamlTag] = None
  def anchor: Option[String] = None
  def withProperties(t: Option[YamlTag], a: Option[String]): Node = this
  def withComments(c: NodeComments): Node = copy(comments = c)

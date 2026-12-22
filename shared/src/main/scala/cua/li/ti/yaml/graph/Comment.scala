package cua.li.ti.yaml.graph

/** A source comment, stored without its leading `#` marker (§6.6). */
final case class Comment(text: String):
  override def toString: String = "#" + text

/** Comments attached to a node:
  *
  *   - `leading`: full-line comments before the node;
  *   - `inline`: the comment at the end of the node's line;
  *   - `trailing`: full-line comments after the node.
  */
final case class NodeComments(
    leading: Vector[Comment] = Vector.empty,
    inline: Option[Comment] = None,
    trailing: Vector[Comment] = Vector.empty
):
  /** Whether there is nothing to preserve. */
  def isEmpty: Boolean = leading.isEmpty && inline.isEmpty && trailing.isEmpty

object NodeComments:
  /** Shared empty comments: every node without comments reuses this instance instead of allocating one. */
  val empty: NodeComments = NodeComments()

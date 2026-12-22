package cua.li.ti.yaml.graph

/** A single document of a stream (§9.1), with its explicit marker information (`---` / `...`), whether directives
  * preceded it, and the comments found around it (§6.6).
  */
final case class Document(
    node: Node,
    explicitStart: Boolean = false,
    explicitEnd: Boolean = false,
    hasDirectives: Boolean = false,
    leadingComments: Vector[Comment] = Vector.empty,
    trailingComments: Vector[Comment] = Vector.empty
)

object Document:
  /** The document without source marks, for structural comparisons. */
  def stripMarks(document: Document): Document = document.copy(node = Node.stripMarks(document.node))

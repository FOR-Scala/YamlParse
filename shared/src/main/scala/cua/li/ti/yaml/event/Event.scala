package cua.li.ti.yaml.event

import cua.li.ti.yaml.graph.*

/** Renders a parsed stream as the yaml-test-suite event format, e.g. `+STR`, `+DOC ---`, `+MAP {}`,
  * `=VAL &anchor <tag> :value`, `=ALI *anchor`.
  */
object Event:

  /** §3.1: serializes a stream as `+STR ... -STR` events (yaml-test-suite format). */
  def stream(docs: Vector[Document]): Vector[String] =
    Vector("+STR") ++ docs.flatMap(document) ++ Vector("-STR")

  /** §3.1: serializes a document, including its `---`/`...` markers (§9.1). */
  def document(doc: Document): Vector[String] =
    (Vector("+DOC" + (if doc.explicitStart then " ---" else ""))
      ++ node(doc.node)
      ++ Vector("-DOC" + (if doc.explicitEnd then " ..." else "")))

  /** §3.1: serializes a node with its anchor/tag properties (§6.9) and style. */
  def node(n: Node): Vector[String] = n match
    case ScalarNode(value, style, tag, anchor, _, _, _) =>
      Vector(s"=VAL${properties(anchor, tag)} ${styleChar(style)}${escape(value)}")
    case SequenceNode(items, style, tag, anchor, _, _, _) =>
      (Vector(s"+SEQ${styleSuffix(style, isSeq = true)}${properties(anchor, tag)}")
        ++ items.flatMap(node)
        ++ Vector("-SEQ"))
    case MappingNode(entries, style, tag, anchor, _, _, _) =>
      (Vector(s"+MAP${styleSuffix(style, isSeq = false)}${properties(anchor, tag)}")
        ++ entries.flatMap { case (k, v) => node(k) ++ node(v) }
        ++ Vector("-MAP"))
    case AliasNode(name, _, _) =>
      Vector(s"=ALI *$name")

  /** §7.4/§8.2: the event suffix for flow collections (`[]` / `{}`). */
  private def styleSuffix(style: CollectionStyle, isSeq: Boolean): String = style match
    case CollectionStyle.Block => ""
    case CollectionStyle.Flow  => if isSeq then " []" else " {}"

  /** §6.9: renders anchor and tag properties in event form. */
  private def properties(anchor: Option[String], tag: Option[cua.li.ti.yaml.model.YamlTag]): String =
    val a = anchor.map(" &" + _).getOrElse("")
    val t = tag
      .map:
        case cua.li.ti.yaml.model.YamlNonSpecificTag   => " <!>"
        case cua.li.ti.yaml.model.YamlVerbatimTag(uri) => s" <$uri>"
        case cua.li.ti.yaml.model.YamlScopedTag(h, s)  => s" <$h$s>"
      .getOrElse("")
    a + t

  /** §7.3: the event style character of a scalar (`:`, `'`, `"`, `|`, `>`). */
  private def styleChar(style: ScalarStyle): Char = style match
    case ScalarStyle.Plain        => ':'
    case ScalarStyle.SingleQuoted => '\''
    case ScalarStyle.DoubleQuoted => '"'
    case ScalarStyle.Literal      => '|'
    case ScalarStyle.Folded       => '>'

  /** Escapes a scalar value for the event format (test-suite convention). */
  def escape(value: String): String =
    val sb = new StringBuilder(value.length)
    value.foreach:
      case '\\' => sb.append("\\\\")
      case '\n' => sb.append("\\n")
      case '\t' => sb.append("\\t")
      case '\r' => sb.append("\\r")
      case '\b' => sb.append("\\b")
      case '\f' => sb.append("\\f")
      case ch   => sb.append(ch)
    sb.toString

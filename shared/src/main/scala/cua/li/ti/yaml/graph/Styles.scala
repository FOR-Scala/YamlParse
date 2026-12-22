package cua.li.ti.yaml.graph

/** §7.3: scalar presentation style of a node. */
enum ScalarStyle:
  case Plain, SingleQuoted, DoubleQuoted, Literal, Folded

/** §7.4/§8.2: collection presentation style of a node. */
enum CollectionStyle:
  case Block, Flow

/** Presentation preference attached to a node and applied by the emitter on top of its style.
  *
  * `Automatic` keeps the node's style (plus whatever [[StyleDefaults]] decides); the other hints let a writer state its
  * intent without re-implementing the YAML style rules at every call site.
  */
enum StyleHint:
  /** Keep the node's explicit style. */
  case Automatic

  /** Prefer a plain scalar; quote only when plain syntax cannot carry the value. */
  case PreferPlain

  /** Prefer a quoted scalar (single quotes when the value allows, double otherwise). */
  case PreferQuoted

  /** Prefer a folded block scalar (`>`); falls back to a quoted scalar where a block is not allowed. */
  case PreferFolded

  /** Prefer a literal block scalar (`|`); falls back to a quoted scalar where a block is not allowed. */
  case PreferLiteral

  /** Prefer flow style for a collection. */
  case PreferFlow

  /** Prefer block style for a non-empty collection. */
  case PreferBlock

/** Common presentation policies applied by the emitter, on top of the per-node [[StyleHint]]s.
  *
  * @param quoteAmbiguous
  *   quote plain scalars whose text would resolve as a non-string (`5`, `true`, `null`, a timestamp...), so that a
  *   written string reads back as the same string.
  * @param singleQuoteWhenPossible
  *   use single quotes for quoted scalars when the value allows it (double quotes otherwise).
  * @param flowSequencesUpTo
  *   render sequences with at most this many items in flow style (0 disables).
  * @param flowMappingsUpTo
  *   render mappings with at most this many entries in flow style (0 disables).
  */
final case class StyleDefaults(
    quoteAmbiguous: Boolean = false,
    singleQuoteWhenPossible: Boolean = false,
    flowSequencesUpTo: Int = 0,
    flowMappingsUpTo: Int = 0
)

object StyleDefaults:
  /** No policy: the node styles and hints are used as they are. */
  val none: StyleDefaults = StyleDefaults()

  /** The choices the SnakeYAML emitter made for this project's documents: quote ambiguous strings, prefer single quotes
    * when the value allows.
    */
  val matchSnakeYaml: StyleDefaults = StyleDefaults(quoteAmbiguous = true, singleQuoteWhenPossible = true)

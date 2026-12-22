package cua.li.ti.yaml

import cua.li.ti.yaml.graph.StyleDefaults

/** Options for parsing and presenting YAML.
  *
  * `preserveComments` keeps comments in the representation graph while parsing and re-emits them while presenting. It
  * is off by default: comments are presentation details (YAML §3.2) that the default load/present paths discard.
  *
  * `lineWidth` is the best-width of the emitter: plain, single-quoted and folded scalars are wrapped at this column
  * when wrapping preserves their value (0 or a negative value disables wrapping). `indent` is the number of spaces per
  * nesting level (the `setIndent` of SnakeYAML). `styleDefaults` aggregates the presentation policy applied on top of
  * each node's `StyleHint`.
  */
final case class FormatOptions(
    preserveComments: Boolean = false,
    lineWidth: Int = 80,
    indent: Int = 2,
    styleDefaults: StyleDefaults = StyleDefaults.none
)

object FormatOptions:
  /** Comments are dropped, lines wrap at 80 columns, no extra style policy (the default). */
  val default: FormatOptions = FormatOptions()

  /** Comments are kept in the representation graph and re-emitted. */
  val preserveComments: FormatOptions = FormatOptions(preserveComments = true)

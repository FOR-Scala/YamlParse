package cua.li.ti.yaml

/** Options for parsing and presenting YAML.
  *
  * `preserveComments` keeps comments in the representation graph while parsing and re-emits them while presenting. It
  * is off by default: comments are presentation details (YAML §3.2) that the default load/present paths discard.
  */
final case class FormatOptions(preserveComments: Boolean = false)

object FormatOptions:
  /** Comments are dropped (the default). */
  val default: FormatOptions = FormatOptions()

  /** Comments are kept in the representation graph and re-emitted. */
  val preserveComments: FormatOptions = FormatOptions(preserveComments = true)

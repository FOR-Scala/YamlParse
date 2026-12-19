package cua.li.ti.yaml.model

/** §6.9.1: a tag property (`c-ns-tag-property`). */
sealed trait YamlTag

/** §6.9.1: `c-non-specific-tag` (`!`). */
case object YamlNonSpecificTag extends YamlTag

/** §6.9.1: `c-verbatim-tag` (`!<uri>`). */
case class YamlVerbatimTag(verbatim: String) extends YamlTag

/** §6.9.1: `c-ns-shorthand-tag` (handle + suffix). */
case class YamlScopedTag(handle: String, tag: String) extends YamlTag

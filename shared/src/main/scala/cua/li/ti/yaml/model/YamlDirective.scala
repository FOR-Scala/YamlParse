package cua.li.ti.yaml.model

/** §6.8: a parsed `%` directive. */
sealed trait YamlDirective

/** §6.8.2: `%YAML` version directive. */
case class YamlDirectiveVersion(version: String) extends YamlDirective

/** §6.8.2: `%TAG` handle directive. */
case class YamlDirectiveTag(handle: String, prefix: String) extends YamlDirective

/** §6.8.1: reserved directive (ignored by conforming parsers). */
case class YamlDirectiveReserved(name: String, params: Seq[String]) extends YamlDirective

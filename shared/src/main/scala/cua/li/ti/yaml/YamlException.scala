package cua.li.ti.yaml

/** The single exception thrown by the throwing convenience methods ([[Yaml.loadOrThrow]]). */
final case class YamlException(error: YamlError) extends RuntimeException(error.toString)

package cua.li.ti.yaml.format

/** All predefined formats, derivation and helpers. */
trait DefaultYamlProtocol extends BasicFormats with CollectionFormats with LiftFormats with YamlDerivation

/** The default protocol instance. */
object DefaultYamlProtocol extends DefaultYamlProtocol

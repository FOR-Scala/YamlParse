package cua.li.ti.yaml.model

/** A `!!float` value: either a non-finite marker or a finite value. */
type YamlBigInfFloat = Either[YamlNonFloat, BigDecimal]

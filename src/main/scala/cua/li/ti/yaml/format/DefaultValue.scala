package cua.li.ti.yaml.format

/** A default value for a field missing from a mapping.
  *
  * Derivation uses it when a key is absent: `Option` fields default to `None`, and users can provide their own
  * instances for other types.
  */
trait DefaultValue[A]:
  def default: A

object DefaultValue:
  /** Builds an instance from a by-name value. */
  def apply[A](value: => A): DefaultValue[A] = new DefaultValue[A]:
    def default: A = value

  /** `Option` fields are optional: a missing key is `None`. */
  given [A]: DefaultValue[Option[A]] = DefaultValue(None)

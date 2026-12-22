package cua.li.ti.yaml.format

/** A default value for a field missing from a mapping.
  *
  * Derivation uses it when a key is absent, before falling back to the case class parameter default. `Option` fields
  * default to `None` through the field format when neither is available, and users can provide their own instances for
  * other types.
  */
trait DefaultValue[A]:
  def default: A

object DefaultValue:
  /** Builds an instance from a by-name value. */
  def apply[A](value: => A): DefaultValue[A] = new DefaultValue[A]:
    def default: A = value

  /** `Option` fields are optional: a missing key is `None`. */
  given [A]: DefaultValue[Option[A]] = DefaultValue(None)

/** Internal: the optional explicit default of one field type.
  *
  * This exists instead of `summonFrom { case d: DefaultValue[t] => ... }`: in an inline match over `MirroredElemTypes`,
  * `t` is an unreduced type variable and `summonFrom` accepts *any* given `DefaultValue[X]` for it (a compiler quirk),
  * so an `Int` field could silently receive `None`. Plain implicit search on this two-level typeclass checks the type
  * properly.
  */
trait FieldDefault[T]:
  def value: Option[Any]

object FieldDefault extends FieldDefaultLowPriority:
  given fromDefaultValue[T](using d: DefaultValue[T]): FieldDefault[T] = new FieldDefault[T]:
    def value: Option[Any] = Some(d.default)

trait FieldDefaultLowPriority:
  given none[T]: FieldDefault[T] = new FieldDefault[T]:
    def value: Option[Any] = None

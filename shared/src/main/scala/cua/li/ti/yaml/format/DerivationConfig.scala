package cua.li.ti.yaml.format

/** How derived field names map to YAML mapping keys. */
enum FieldNaming:
  /** The Scala parameter name, unchanged. */
  case Identity

  /** `camelCase` / `PascalCase` to `snake_case`. */
  case SnakeCase

  /** `camelCase` / `PascalCase` to `kebab-case`. */
  case KebabCase

  /** Any other convention, given as a function from the Scala label to the YAML key. */
  case Custom(f: String => String)

  /** Applies the naming to a field label. */
  def apply(label: String): String = this match
    case Identity  => label
    case SnakeCase => FieldNaming.words(label).mkString("_").toLowerCase
    case KebabCase => FieldNaming.words(label).mkString("-").toLowerCase
    case Custom(f) => f(label)

object FieldNaming:
  /** Splits a label on separators and camel-case boundaries (for reuse by custom namings). */
  def words(label: String): List[String] =
    label
      .split("[_-]")
      .toList
      .filter(_.nonEmpty)
      .flatMap: part =>
        val words = List.newBuilder[String]
        val current = new StringBuilder
        var i = 0
        while i < part.length do
          val ch = part(i)
          if i > 0 && ch.isUpper && (part(i - 1).isLower || part(i - 1).isDigit) then
            words += current.toString
            current.clear()
          current += ch
          i += 1
        if current.nonEmpty then words += current.toString
        words.result()

/** What to do when a mapping has an explicit `null` for a field.
  *
  * A missing key is handled separately: an explicit `DefaultValue`, then the case class parameter default, then the
  * field format applied to `null` (which makes `Option` fields `None`).
  */
enum NullPolicy:
  /** Treat `field: null` like a missing key: use the field default when there is one. */
  case UseDefault

  /** Pass the `null` to the field format (the historical behavior: `Option` becomes `None`, other types fail). */
  case KeepNull

  /** Reject an explicit `null` for the field. */
  case Reject

/** Naming, aliases and strictness of the derived product formats.
  *
  * @param fieldNaming
  *   how Scala field labels become YAML keys.
  * @param strictUnknownKeys
  *   reject mapping keys that match no field (canonical name or alias).
  * @param aliases
  *   alternative YAML keys per Scala field label, for reading only: any alias is accepted, the canonical key is always
  *   written. When several aliases of the same field appear in a mapping, the last one in document order wins.
  * @param nullPolicy
  *   what an explicit `null` value means for a field.
  */
final case class DerivationConfig(
    fieldNaming: FieldNaming = FieldNaming.Identity,
    strictUnknownKeys: Boolean = false,
    aliases: Map[String, List[String]] = Map.empty,
    nullPolicy: NullPolicy = NullPolicy.KeepNull
):
  /** Adds aliases for one field label. */
  def withAliases(label: String, alternative: String*): DerivationConfig =
    copy(aliases = aliases.updated(label, aliases.getOrElse(label, Nil) ++ alternative))

object DerivationConfig:
  /** Scala field names as-is, unknown keys ignored (the default). */
  val default: DerivationConfig = DerivationConfig()

  /** Fields named in `snake_case`. */
  val snakeCase: DerivationConfig = DerivationConfig(fieldNaming = FieldNaming.SnakeCase)

  /** Fields named in `kebab-case`. */
  val kebabCase: DerivationConfig = DerivationConfig(fieldNaming = FieldNaming.KebabCase)

  /** Unknown mapping keys are rejected. */
  val strict: DerivationConfig = DerivationConfig(strictUnknownKeys = true)

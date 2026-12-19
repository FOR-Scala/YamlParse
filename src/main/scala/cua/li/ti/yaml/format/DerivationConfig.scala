package cua.li.ti.yaml.format

/** How derived field names map to YAML mapping keys. */
enum FieldNaming:
  /** The Scala parameter name, unchanged. */
  case Identity

  /** `camelCase` / `PascalCase` to `snake_case`. */
  case SnakeCase

  /** `camelCase` / `PascalCase` to `kebab-case`. */
  case KebabCase

  /** Applies the naming to a field label. */
  def apply(label: String): String = this match
    case Identity  => label
    case SnakeCase => FieldNaming.words(label).mkString("_").toLowerCase
    case KebabCase => FieldNaming.words(label).mkString("-").toLowerCase

object FieldNaming:
  /** Splits a label on separators and camel-case boundaries. */
  private[format] def words(label: String): List[String] =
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

/** Naming and strictness of the derived product formats. */
final case class DerivationConfig(
    fieldNaming: FieldNaming = FieldNaming.Identity,
    strictUnknownKeys: Boolean = false
)

object DerivationConfig:
  /** Scala field names as-is, unknown keys ignored (the default). */
  val default: DerivationConfig = DerivationConfig()

  /** Fields named in `snake_case`. */
  val snakeCase: DerivationConfig = DerivationConfig(fieldNaming = FieldNaming.SnakeCase)

  /** Fields named in `kebab-case`. */
  val kebabCase: DerivationConfig = DerivationConfig(fieldNaming = FieldNaming.KebabCase)

  /** Unknown mapping keys are rejected. */
  val strict: DerivationConfig = DerivationConfig(strictUnknownKeys = true)

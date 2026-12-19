package cua.li.ti.yaml.parser

import cua.li.ti.yaml.FormatOptions
import cua.li.ti.yaml.model.YamlDirectiveVersion
import cua.li.ti.yaml.schema.YamlTagContext

import scala.collection.mutable

/** Immutable parsing context: the `(n, c)` parameters of the spec's grammar (indentation, style) plus the block-scalar
  * chomping state (§6.1, §8.1.1).
  */
final case class Ctx(indent: Int, style: Style, chomp: Chomp):
  /** Runs nested rules with a different style `c` (§6.3). */
  def inStyle(s: Style): Ctx = if s == style then this else copy(style = s)

object Ctx:
  val initial: Ctx = Ctx(indent = -1, style = Style.BlockIn, chomp = Chomp.Clip)

/** Mutable state shared by the whole parse: tag handle definitions (§6.8.2) and the current YAML version (§6.8.2).
  * Directives do not cross document boundaries (§9.1).
  */
final class Session(val options: FormatOptions = FormatOptions.default):
  var documentVersion: Option[YamlDirectiveVersion] = None
  val tagContext: YamlTagContext = YamlTagContext()
  val tagDirectives: mutable.Set[String] = mutable.Set.empty

  /** Whether comments are kept in the representation graph (§6.6). */
  def preserveComments: Boolean = options.preserveComments

  /** Resets per-document state before a new document (§9.1). */
  def resetDocument(): Unit =
    documentVersion = None
    tagContext.reset()
    tagDirectives.clear()

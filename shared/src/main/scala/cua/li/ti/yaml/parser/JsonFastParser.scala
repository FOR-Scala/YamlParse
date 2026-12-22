package cua.li.ti.yaml.parser

import cua.li.ti.yaml.model.*

import scala.collection.mutable

/** A strict-JSON fast path over a string, building the constructed AST directly.
  *
  * The YAML grammar is a superset of JSON, so a document accepted here means the same as under the full parser (with
  * the JSON schema). Anything JSON does not allow returns `None`, and the caller falls back to the full parser.
  *
  * Tabs in whitespace are refused on purpose: JSON allows them, YAML does not (indentation), so the fast path keeps
  * YAML semantics. Only collection roots (`{`/`[`) are fast-pathed; a root scalar goes to the full parser.
  */
object JsonFastParser:

  /** The parsed document, or `None` when the input is not strict JSON. */
  def parse(input: String): Option[Vector[YamlNode]] =
    val parser = new JsonFastParser(input)
    parser.run()

private final class JsonFastParser(input: String):

  private var pos = 0

  private def peek: Int = if pos < input.length then input.charAt(pos) else -1

  private def at(character: Char): Boolean = peek == character

  private def digit: Boolean = peek >= '0' && peek <= '9'

  /** Spaces and line breaks only (no tabs, see the object comment). */
  private def skipWhitespace(): Unit =
    while pos < input.length && (input.charAt(pos) == ' ' || input.charAt(pos) == '\n' || input.charAt(pos) == '\r') do
      pos += 1

  def run(): Option[Vector[YamlNode]] =
    skipWhitespace()
    if !at('{') && !at('[') then return None
    value() match
      case Some(node) =>
        skipWhitespace()
        if pos == input.length then Some(Vector(node)) else None
      case None => None

  private def value(): Option[YamlNode] =
    peek match
      case '{'                                     => mapping()
      case '['                                     => sequence()
      case '"'                                     => string().map(YamlStr.apply)
      case 't'                                     => literal("true", YamlBool(true))
      case 'f'                                     => literal("false", YamlBool(false))
      case 'n'                                     => literal("null", YamlNull())
      case c if c == '-' || (c >= '0' && c <= '9') => number()
      case _                                       => None

  private def literal(word: String, node: YamlNode): Option[YamlNode] =
    if input.startsWith(word, pos) then
      pos += word.length
      Some(node)
    else None

  private def mapping(): Option[YamlNode] =
    pos += 1 // {
    skipWhitespace()
    if at('}') then
      pos += 1
      return Some(YamlMap(mutable.LinkedHashMap.empty))
    val entries = Vector.newBuilder[(YamlNode, YamlNode)]
    val keys = mutable.Set.empty[String]
    var done: Option[YamlNode] = null
    while done == null do
      skipWhitespace()
      if !at('"') then return None
      val key = string() match
        case Some(text) => text
        case None       => return None
      // Duplicate keys are not YAML: leave the decision to the full parser.
      if !keys.add(key) then return None
      skipWhitespace()
      if !at(':') then return None
      pos += 1
      skipWhitespace()
      value() match
        case Some(value) => entries += YamlStr(key) -> value
        case None        => return None
      skipWhitespace()
      if at(',') then pos += 1
      else if at('}') then
        pos += 1
        done = Some(YamlMap(mutable.LinkedHashMap(entries.result()*)))
      else return None
    done

  private def sequence(): Option[YamlNode] =
    pos += 1 // [
    skipWhitespace()
    if at(']') then
      pos += 1
      return Some(YamlSeq(Seq.empty))
    val items = Vector.newBuilder[YamlNode]
    var done: Option[YamlNode] = null
    while done == null do
      skipWhitespace()
      value() match
        case Some(item) => items += item
        case None       => return None
      skipWhitespace()
      if at(',') then pos += 1
      else if at(']') then
        pos += 1
        done = Some(YamlSeq(items.result()))
      else return None
    done

  /** A JSON string, with its escapes decoded (`\uXXXX` stays as the raw UTF-16 unit, like the YAML escapes). */
  private def string(): Option[String] =
    pos += 1 // opening quote
    val text = new StringBuilder
    var done: Option[String] = null
    while done == null do
      if pos >= input.length then return None
      input.charAt(pos) match
        case '"' =>
          pos += 1
          done = Some(text.toString)
        case '\\' =>
          pos += 1
          if pos >= input.length then return None
          input.charAt(pos) match
            case '"'  => text.append('"'); pos += 1
            case '\\' => text.append('\\'); pos += 1
            case '/'  => text.append('/'); pos += 1
            case 'b'  => text.append('\b'); pos += 1
            case 'f'  => text.append('\f'); pos += 1
            case 'n'  => text.append('\n'); pos += 1
            case 'r'  => text.append('\r'); pos += 1
            case 't'  => text.append('\t'); pos += 1
            case 'u'  =>
              if pos + 4 >= input.length then return None
              val hex = input.substring(pos + 1, pos + 5)
              try text.append(Integer.parseInt(hex, 16).toChar)
              catch case _: NumberFormatException => return None
              pos += 5
            case _ => return None
        case c if c < ' ' => return None // raw control characters are not JSON
        case c            =>
          text.append(c)
          pos += 1
    done

  private def number(): Option[YamlNode] =
    val start = pos
    if at('-') then pos += 1
    if !digit then return None
    if at('0') then pos += 1
    else while digit do pos += 1
    var fractional = false
    if at('.') then
      fractional = true
      pos += 1
      if !digit then return None
      while digit do pos += 1
    if at('e') || at('E') then
      fractional = true
      pos += 1
      if at('+') || at('-') then pos += 1
      if !digit then return None
      while digit do pos += 1
    val text = input.substring(start, pos)
    if fractional then Some(YamlFloat(Right(BigDecimal(text))))
    else Some(YamlInt(BigInt(text)))

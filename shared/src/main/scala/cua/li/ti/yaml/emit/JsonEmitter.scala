package cua.li.ti.yaml.emit

import cua.li.ti.yaml.model.*

import java.util.Base64

/** Presents a constructed node as JSON text (the JSON subset of YAML): strings are always double quoted and collections
  * are always flow, so the output is valid JSON.
  *
  * `indent` is the number of spaces per nesting level; a non-positive value emits compact JSON.
  */
object JsonEmitter:

  /** The JSON text of a node, or the path of the first value that JSON cannot represent. */
  def emit(node: YamlNode, indent: Int = 2): Either[String, String] =
    write(node, "$", indent, 0)

  private def write(node: YamlNode, path: String, indent: Int, depth: Int): Either[String, String] =
    node match
      case YamlStr(text)            => Right(NodeEmitter.doubleQuoted(text))
      case YamlInt(integer)         => Right(integer.toString)
      case YamlBool(boolean)        => Right(boolean.toString)
      case YamlNull()               => Right("null")
      case YamlFloat(Right(value))  => Right(value.toString)
      case YamlFloat(Left(special)) =>
        Left(s"$path: ${special} is not representable in JSON")
      case YamlTimestamp(instant) => Right(NodeEmitter.doubleQuoted(instant.toString))
      case YamlBinary(bytes)      => Right(NodeEmitter.doubleQuoted(Base64.getEncoder.encodeToString(bytes)))
      case YamlAlias(name)        => Left(s"$path: alias '$name' is not resolved")
      case YamlSeq(values)        => elements(values, path, indent, depth)
      case YamlSet(values)        => elements(values.toVector, path, indent, depth)
      case map: YamlMapNode       => fields(map.pairs.toVector, path, indent, depth)
      case YamlPairs(values)      =>
        sequence(
          values.zipWithIndex.map: (pair, index) =>
            fields(Vector(pair.key -> pair.value), s"$path[$index]", indent, depth + 1)
        ).map(rendered => wrap("[", "]", rendered, indent, depth))
      case YamlKeyValue(key, value) => fields(Vector(key -> value), path, indent, depth)

  /** A JSON array of nodes. */
  private def elements(values: Seq[YamlNode], path: String, indent: Int, depth: Int): Either[String, String] =
    sequence(
      values.zipWithIndex.map((value, index) => write(value, s"$path[$index]", indent, depth + 1))
    ).map(rendered => wrap("[", "]", rendered, indent, depth))

  /** A JSON object: keys must be scalars (read as text) and stay unique once read as text. */
  private def fields(
      entries: Vector[(YamlNode, YamlNode)],
      path: String,
      indent: Int,
      depth: Int
  ): Either[String, String] =
    val keyed = entries.map((key, value) => keyText(key).map(text => (text, value)))
    keyed.collectFirst { case Left(error) => error } match
      case Some(error) => Left(s"$path: $error")
      case None        =>
        val resolved = keyed.collect { case Right(pair) => pair }
        val duplicate = resolved.map(_._1).groupBy(identity).collectFirst { case (text, all) if all.size > 1 => text }
        duplicate match
          case Some(text) => Left(s"$path: duplicate key '$text' once read as text")
          case None       =>
            sequence(
              resolved.map: (text, value) =>
                write(value, fieldPath(path, text), indent, depth + 1)
                  .map(rendered => NodeEmitter.doubleQuoted(text) + (if indent > 0 then ": " else ":") + rendered)
            ).map(rendered => wrap("{", "}", rendered, indent, depth))

  /** A key as a path segment: `.name` for plain names, `["..."]` (JSONPath bracket notation) otherwise, so a key with
    * `.` or `[` stays unambiguous.
    */
  private def fieldPath(path: String, key: String): String =
    if key.nonEmpty && !key.head.isDigit && key.forall(ch => ch.isLetterOrDigit || ch == '_') then s"$path.$key"
    else s"$path[${NodeEmitter.doubleQuoted(key)}]"

  /** The JSON key of a YAML key node: scalars read as text, collections have no JSON key.
    *
    * A non-finite float is text here (`.inf`, `.nan`) even though it is an error as a value: JSON has no non-finite
    * numbers, but a key is only ever text.
    */
  private def keyText(node: YamlNode): Either[String, String] =
    node match
      case YamlStr(text)            => Right(text)
      case YamlInt(integer)         => Right(integer.toString)
      case YamlBool(boolean)        => Right(boolean.toString)
      case YamlNull()               => Right("null")
      case YamlFloat(Right(value))  => Right(value.toString)
      case YamlFloat(Left(special)) => Right(special.toString)
      case YamlTimestamp(instant)   => Right(instant.toString)
      case YamlBinary(bytes)        => Right(Base64.getEncoder.encodeToString(bytes))
      case other                    => Left(s"key is not a scalar: $other")

  /** Sequences `Either`s, keeping the first error. */
  private def sequence(parts: Seq[Either[String, String]]): Either[String, Vector[String]] =
    parts.foldLeft[Either[String, Vector[String]]](Right(Vector.empty)):
      case (acc, part) =>
        for
          done <- acc
          next <- part
        yield done :+ next

  /** Wraps the rendered items in a collection, one per line when indenting and compact otherwise. */
  private def wrap(open: String, close: String, items: Vector[String], indent: Int, depth: Int): String =
    if items.isEmpty then open + close
    else if indent <= 0 then open + items.mkString(",") + close
    else
      val pad = " " * (indent * (depth + 1))
      val endPad = " " * (indent * depth)
      open + "\n" + items.map(pad + _).mkString(",\n") + "\n" + endPad + close

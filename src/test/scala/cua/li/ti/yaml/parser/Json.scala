package cua.li.ti.yaml.parser

import cua.li.ti.yaml.model.*

/** Minimal JSON value/parser used by the conformance harness for exact (BigDecimal) number comparison against the
  * suite's in.json files.
  */
enum Json:
  case Null
  case Bool(value: Boolean)
  case Num(value: BigDecimal)
  case Str(value: String)
  case Arr(items: Vector[Json])
  case Obj(fields: Vector[(String, Json)])

  def normalized: Json = this match
    case Obj(fields) => Json.Obj(fields.sortBy(_._1).map { case (k, v) => (k, v.normalized) })
    case Arr(items)  => Json.Arr(items.map(_.normalized))
    case other       => other

object Json:

  def parse(input: String): Either[String, Json] =
    val p = new JsonParser(input)
    p.skipWs()
    val value = p.value()
    p.skipWs()
    if value.isRight && p.pos != input.length then Left(s"trailing input at ${p.pos}")
    else value

  /** Converts a composed YamlNode (JSON schema) to a Json value. */
  def fromYaml(node: YamlNode): Either[String, Json] = node match
    case YamlStr(s)          => Right(Json.Str(s))
    case YamlInt(i)          => Right(Json.Num(BigDecimal(i)))
    case YamlFloat(Right(b)) => Right(Json.Num(b))
    case YamlFloat(Left(f))  => Left(s"cannot represent $f in JSON")
    case YamlBool(b)         => Right(Json.Bool(b))
    case YamlNull()          => Right(Json.Null)
    case YamlSeq(values)     =>
      values
        .foldLeft[Either[String, Vector[Json]]](Right(Vector.empty)): (acc, item) =>
          for done <- acc; j <- fromYaml(item) yield done :+ j
        .map(Json.Arr.apply)
    case m: YamlMapNode =>
      m.pairs
        .foldLeft[Either[String, Vector[(String, Json)]]](Right(Vector.empty)):
          case (acc, (k, v)) =>
            for
              done <- acc
              key <- k match
                case YamlStr(s) => Right(s)
                case other      => Left(s"non-string mapping key $other cannot be represented in JSON")
              value <- fromYaml(v)
            yield done :+ (key -> value)
        .map(Json.Obj.apply)
    case other => Left(s"cannot represent $other in JSON")

  private final class JsonParser(input: String):
    var pos = 0
    private def peek: Option[Char] = if pos < input.length then Some(input(pos)) else None
    private def ch: Char = input(pos)
    def skipWs(): Unit = while pos < input.length && " \t\r\n".contains(input(pos)) do pos += 1

    def value(): Either[String, Json] =
      if pos >= input.length then Left("unexpected end of JSON")
      else
        ch match
          case '{'                        => obj()
          case '['                        => arr()
          case '"'                        => string()
          case 't'                        => literal("true", Json.Bool(true))
          case 'f'                        => literal("false", Json.Bool(false))
          case 'n'                        => literal("null", Json.Null)
          case c if c == '-' || c.isDigit => number()
          case c                          => Left(s"unexpected '$c' at $pos")

    private def literal(text: String, value: Json): Either[String, Json] =
      if input.startsWith(text, pos) then
        pos += text.length; Right(value)
      else Left(s"expected $text at $pos")

    private def number(): Either[String, Json] =
      val start = pos
      if peek.contains('-') then pos += 1
      while pos < input.length && input(pos).isDigit do pos += 1
      if pos < input.length && input(pos) == '.' then
        pos += 1
        while pos < input.length && input(pos).isDigit do pos += 1
      if pos < input.length && (input(pos) == 'e' || input(pos) == 'E') then
        pos += 1
        if pos < input.length && (input(pos) == '+' || input(pos) == '-') then pos += 1
        while pos < input.length && input(pos).isDigit do pos += 1
      scala.util.Try(BigDecimal(input.substring(start, pos))).toEither.left.map(_.getMessage).map(Json.Num.apply)

    private def string(): Either[String, Json.Str] =
      pos += 1 // opening quote
      val sb = new StringBuilder
      var result: Either[String, Json.Str] = null
      while result == null do
        if pos >= input.length then result = Left("unterminated string")
        else
          ch match
            case '"'  => pos += 1; result = Right(Json.Str(sb.toString))
            case '\\' =>
              pos += 1
              if pos >= input.length then result = Left("unterminated escape")
              else
                input(pos) match
                  case '"'  => sb.append('"'); pos += 1
                  case '\\' => sb.append('\\'); pos += 1
                  case '/'  => sb.append('/'); pos += 1
                  case 'b'  => sb.append('\b'); pos += 1
                  case 'f'  => sb.append('\f'); pos += 1
                  case 'n'  => sb.append('\n'); pos += 1
                  case 'r'  => sb.append('\r'); pos += 1
                  case 't'  => sb.append('\t'); pos += 1
                  case 'u'  =>
                    val hex = input.substring(math.min(pos + 1, input.length), math.min(pos + 5, input.length))
                    scala.util.Try(Integer.parseInt(hex, 16)).toEither match
                      case Right(code) => sb.append(code.toChar); pos += 5
                      case Left(_)     => result = Left(s"bad unicode escape at $pos")
                  case other => result = Left(s"bad escape \\$other at $pos")
            case c => sb.append(c); pos += 1
      result

    private def arr(): Either[String, Json] =
      pos += 1
      skipWs()
      if peek.contains(']') then
        pos += 1; Right(Json.Arr(Vector.empty))
      else
        val items = Vector.newBuilder[Json]
        var result: Either[String, Json] = null
        while result == null do
          skipWs()
          value() match
            case Right(v) => items += v
            case Left(e)  => result = Left(e)
          if result == null then
            skipWs()
            if peek.contains(',') then pos += 1
            else if peek.contains(']') then
              pos += 1; result = Right(Json.Arr(items.result()))
            else result = Left(s"expected ',' or ']' at $pos")
        result

    private def obj(): Either[String, Json] =
      pos += 1
      skipWs()
      if peek.contains('}') then
        pos += 1; Right(Json.Obj(Vector.empty))
      else
        val fields = Vector.newBuilder[(String, Json)]
        var result: Either[String, Json] = null
        while result == null do
          skipWs()
          string() match
            case Right(Json.Str(key)) =>
              skipWs()
              if peek.contains(':') then
                pos += 1
                skipWs()
                value() match
                  case Right(v) => fields += (key -> v)
                  case Left(e)  => result = Left(e)
              else result = Left(s"expected ':' at $pos")
            case Left(e) => result = Left(e)
          if result == null then
            skipWs()
            if peek.contains(',') then pos += 1
            else if peek.contains('}') then
              pos += 1; result = Right(Json.Obj(fields.result()))
            else result = Left(s"expected ',' or '}' at $pos")
        result

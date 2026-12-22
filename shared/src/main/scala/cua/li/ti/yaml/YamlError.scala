package cua.li.ti.yaml

/** A structured YAML problem (§3.1.3: each error is associated with a *problem mark* in the stream).
  *
  * `line` and `column` are 1-based marks into the input; `(0, 0)` means the problem has no source position (for example
  * a schema or composition error detected after parsing). `source` holds the offending input line, used to render a
  * caret in [[toString]]. `path` is the field path of a construction failure, outermost first (sequence indices and
  * mapping keys are written as `[i]` / `[key]`).
  */
final case class YamlError(line: Int, column: Int, problem: String, source: String = "", path: List[String] = Nil):

  /** True when the error carries a §3.1.3 problem mark. */
  def hasMark: Boolean = line > 0 && column > 0

  /** The path rendered as `a.b[2].c`, or the empty string. */
  def pathText: String = YamlPath.render(path)

  /** §3.1.3: renders the path, mark, problem, source line and caret. */
  override def toString: String =
    val location = if path.nonEmpty then pathText + ": " else ""
    val mark = if hasMark then s"$line:$column: " else ""
    val excerpt =
      if hasMark && source.nonEmpty then s"\n$source\n${" " * math.min(math.max(column - 1, 0), source.length)}^"
      else ""
    location + mark + problem + excerpt

object YamlError:

  /** Builds an error whose mark is the 1-based line/column of `index` (§3.1.3), optionally with a field path. */
  def at(index: Int, input: String, problem: String, path: List[String] = Nil): YamlError =
    val clamped = math.max(0, math.min(index, input.length))
    var line = 1
    var lineStart = 0
    var i = 0
    while i < clamped do
      if input(i) == '\n' then
        line += 1
        lineStart = i + 1
      i += 1
    val column = clamped - lineStart + 1
    var lineEnd = input.indexOf('\n', lineStart)
    if lineEnd < 0 then lineEnd = input.length
    val sourceLine = input.substring(lineStart, lineEnd).stripSuffix("\r")
    YamlError(line, column, problem, sourceLine, path)

  /** An error without a source mark (§3.1.3 mark-less problem), optionally with a field path. */
  def semantic(problem: String, path: List[String] = Nil): YamlError = YamlError(0, 0, problem, "", path)

/** Renders field paths: plain names are joined with `.`, bracketed segments (indices and keys) attach to the previous
  * segment, so `List("perguntas", "[2]", "nsnr")` becomes `perguntas[2].nsnr`.
  */
object YamlPath:
  def render(segments: List[String]): String =
    segments.foldLeft(""):
      case ("", segment)                             => segment
      case (acc, segment) if segment.startsWith("[") => acc + segment
      case (acc, segment)                            => acc + "." + segment

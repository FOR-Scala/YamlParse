package cua.li.ti.yaml.parser

import fastparse.*
import fastparse.NoWhitespace.*

/** Character set productions of YAML 1.2.2 §5.1-§5.6.
  *
  * Each rule follows the corresponding specification production; comments reference the paragraph and the production
  * name.
  */
trait Characters:
  // 5.1. Character Set
  /** §5.1: c-printable, 8-bit subset (`#x9 | #xA | #xD | [#x20-#x7E] | #x85`). */
  def _c8Bit(using P[Any]): P[Unit] = P(CharIn("\u0009\u000A\u000D\u0085", "\u0020-\u007E"))

  /** §5.1: c-printable, 16-bit subset (`[#xA0-#xD7FF] | [#xE000-#xFFFD]`). */
  def _c16Bit(using P[Any]): P[Unit] = P(CharIn("\u00A0-\uD7FF", "\uE000-\uFFFD"))

  /** §5.1: c-printable, 32-bit subset (a surrogate pair). */
  def _c32Bit(using P[Any]): P[Unit] = P(CharIn("\uD800-\uDBFF") ~ CharIn("\uDC00-\uDFFF"))

  /** §5.1: `c-printable`. */
  def cPrintable(using P[Any]): P[Unit] = P(_c8Bit | _c16Bit | _c32Bit)

  /** §5.1: `nb-json` (the JSON-compatible subset of printable characters). */
  def nbJson(using P[Any]): P[Unit] = P(CharIn("\u0009", "\u0020-\uD7FF", "\uE000-\uFFFD") | _c32Bit)
  // 5.2. Character Encodings
  /** §5.2: `c-byte-order-mark` (`#xFEFF`). */
  def cByteOrderMark(using P[Any]): P[Unit] = P("\uFEFF")
  // 5.3. Indicator Characters
  /** §5.3: `c-comment` (`#`). */
  def cComment(using P[Any]): P[Unit] = P("#")

  /** §5.3: `c-reserved` (`@` | `` ` ``). */
  def cReserved(using P[Any]): P[Unit] = P(CharIn("@`"))

  /** §5.3: `c-indicator` (the full indicator set). */
  def cIndicator(using P[Any]): P[Unit] = P(CharIn("\\-?:,[]{}#&*!|>'\"%@`"))

  /** §5.3: `c-flow-indicator` (`,` `[` `]` `{` `}`). */
  def cFlowIndicator(using P[Any]): P[Unit] = P(CharIn(",[]{}"))
  // 5.4. Line Break Characters
  /** §5.4: `b-line-feed` (`#xA`). */
  def bLineFeed(using P[Any]): P[Unit] = P("\n")

  /** §5.4: `b-carriage-return` (`#xD`). */
  def bCarriageReturn(using P[Any]): P[Unit] = P("\r")

  /** §5.4: `b-char` (`b-line-feed | b-carriage-return`). */
  def bChar(using P[Any]): P[Unit] = P(CharIn("\n\r"))

  /** §5.4: `nb-char` (`c-printable - b-char - c-byte-order-mark`). */
  def nbChar(using P[Any]): P[Unit] = P(!(bChar | cByteOrderMark) ~ cPrintable)

  /** §5.4: a run of `nb-char`, scanned in a single pass and captured.
    *
    * Equivalent to `nbChar.rep(min).!` with one parser call per run instead of one per character.
    */
  def nbCharRun(min: Int = 0)(using ctx: P[Any]): P[String] =
    val input = ctx.input
    val start = ctx.index
    var i = start
    var go = true
    while go && input.isReachable(i) do
      val ch = input(i)
      if ch == '\n' || ch == '\r' || ch == '\uFEFF' then go = false
      else if ch == '\t' || ch == '\u0085' || (ch >= ' ' && ch <= '~') then i += 1
      else if ch >= '\u00A0' && ch <= '\uD7FF' then i += 1
      else if ch >= '\uE000' && ch <= '\uFFFD' then i += 1
      else if ch >= '\uD800' && ch <= '\uDBFF' then
        if input.isReachable(i + 1) && input(i + 1) >= '\uDC00' && input(i + 1) <= '\uDFFF' then i += 2
        else go = false
      else go = false
    if i - start < min then ctx.freshFailure()
    else ctx.freshSuccess(input.slice(start, i), i)

  /** §5.4: `b-break` (`b-line-feed | b-carriage-return | b-carriage-return b-line-feed`). */
  def bBreak(using P[Any]): P[Unit] = P("\r\n" | "\n" | "\r")

  /** §5.4: `b-as-line-feed` (any break normalized to a line feed). */
  def bAsLineFeed(using P[Any]): P[String] = P(bBreak).map(_ => "\n")

  /** §5.4: `b-non-content` (a break that ends a content line). */
  def bNonContent(using P[Any]): P[Unit] = bBreak
  // 5.5. White Space Characters
  /** §5.5: `s-space` (`#x20`). */
  def sSpace(using P[Any]): P[Unit] = P(" ")

  /** §5.5: `s-tab` (`#x9`). */
  def sTab(using P[Any]): P[Unit] = P("\t")

  /** §5.5: `s-white` (`#x9 | #x20`). */
  def sWhite(using P[Any]): P[Unit] = P(CharIn(" \t"))
  // 5.6. Miscellaneous Characters
  /** §5.6: `ns-char` (`nb-char - s-white`). */
  def nsChar(using P[Any]): P[Unit] = P(!sWhite ~ nbChar)

  /** §5.6: `ns-dec-digit` (`[0-9]`). */
  def nsDecDigit(using P[Any]): P[String] = P(CharPred(_.isDigit).!)

  /** §5.6: `ns-hex-digit` (`[0-9a-fA-F]`). */
  def nsHexDigit(using P[Any]): P[Unit] = P(CharIn("0-9a-fA-F"))

  /** §5.6: `ns-ascii-letter` (`[a-zA-Z]`). */
  def nsAsciiLetter(using P[Any]): P[Unit] = P(CharIn("a-zA-Z"))

  /** §5.6: `ns-word-char` (`ns-dec-digit | ns-ascii-letter | "-"`). */
  def nsWordChar(using P[Any]): P[Unit] = P(nsAsciiLetter | nsDecDigit | CharIn("\\-"))

  /** §5.6: `ns-uri-char` (word characters, `%` escapes and the URI punctuation set). */
  def nsUriChar(using P[Any]): P[Unit] = P(
    nsWordChar | ("%" ~ nsHexDigit.rep(exactly = 2)) | CharIn("#;/?:@&=+$,_.!~*'()[]")
  )

  /** §5.6: `ns-tag-char` (`ns-uri-char - "!" - c-flow-indicator`). */
  def nsTagChar(using P[Any]): P[Unit] = P(!(cFlowIndicator | "!") ~ nsUriChar)
  // 5.7. Escaped Characters are decoded while parsing quoted scalars
  // (see FlowStyles.nsEscCharValue).

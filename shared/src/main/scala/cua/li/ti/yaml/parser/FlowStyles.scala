package cua.li.ti.yaml.parser

import cua.li.ti.yaml.graph.*

import fastparse.*
import fastparse.NoWhitespace.*

trait FlowStyles extends Structures:

  /** Decodes a hexadecimal escape payload into a character (§5.7). */
  private def hexToString(hex: String): String =
    new String(Character.toChars(Integer.parseInt(hex, 16)))

  // 7.1. Alias Nodes
  /** §7.1: `c-ns-alias-node` - `*` followed by an anchor name. */
  def cnsAliasNode(using P[Any]): P[Node] = P("*" ~ nsAnchorName).map(name => AliasNode(name))

  // 7.2. Empty Nodes
  /** The empty plain scalar, shared: nodes are immutable, so the many empty keys/values reuse one instance. */
  private val emptyScalar: ScalarNode = ScalarNode("")

  /** §7.2: `e-scalar` - the empty node (an empty plain scalar). */
  def eScalar(using P[Any]): P[Node] = marked(P(Pass(emptyScalar)))

  /** §7.2: `e-node` - an empty scalar, used for empty keys and values. */
  def eNode(using P[Any]): P[Node] = eScalar

  // 7.3. Flow Scalar Styles
  // 7.3.1. Double-Quoted Style

  /** §5.7 / §7.3.1: `ns-esc-char` - a backslash escape, decoded to its value. */
  def nsEscCharValue(using P[Any]): P[String] =
    P(
      "\\" ~ (CharIn("0").map(_ => "\u0000") |
        "a".map(_ => "\u0007") |
        "b".map(_ => "\b") |
        CharIn("t\t").map(_ => "\t") |
        "n".map(_ => "\n") |
        "v".map(_ => "\u000B") |
        "f".map(_ => "\f") |
        "r".map(_ => "\r") |
        "e".map(_ => "\u001B") |
        " ".map(_ => " ") |
        "\"".map(_ => "\"") |
        "/".map(_ => "/") |
        "\\".map(_ => "\\") |
        "N".map(_ => "\u0085") |
        "_".map(_ => "\u00A0") |
        "L".map(_ => "\u2028") |
        "P".map(_ => "\u2029") |
        "x" ~ nsHexDigit.rep(exactly = 2).!.map(hexToString) |
        "u" ~ nsHexDigit.rep(exactly = 4).!.map(hexToString) |
        "U" ~ nsHexDigit.rep(exactly = 8).!.map(hexToString))
    )

  /** §7.3.1: the escaped line break is excluded, but trailing white space before it is preserved.
    */
  def sDoubleEscaped(c: Ctx)(using P[Any]): P[String] =
    P(sWhite.rep.!).flatMapX: spaces =>
      P("\\" ~ bNonContent ~ (lEmpty(c) ~ Pass(1)).rep ~ sFlowLinePrefix(c)).map(_ => spaces)

  /** True when the next non-space character is a mapping `:` (custom-parser guard used to skip pair attempts on plain
    * sequence elements).
    */
  private def colonAhead(using ctx: P[Any]): Boolean =
    var i = ctx.index
    while ctx.input.isReachable(i) && (ctx.input(i) == ' ' || ctx.input(i) == '\t') do i += 1
    ctx.input.isReachable(i) && ctx.input(i) == ':'

  /** The next input character, or NUL at end of input (custom-parser guard). */
  protected def peekChar(using ctx: P[Any]): Char =
    if ctx.input.isReachable(ctx.index) then ctx.input(ctx.index) else '\u0000'

  /** True when `s-separate` can consume anything here: both of its branches start with white space, a line break or the
    * end of input (`#` alone is not separation). When false, calling it can only fail.
    */
  private def separationAhead(using ctx: P[Any]): Boolean =
    val i = ctx.index
    !ctx.input.isReachable(i) || {
      val ch = ctx.input(i)
      ch == ' ' || ch == '\t' || ch == '\n' || ch == '\r'
    }

  /** §5.1: `nb-json` at `i` (`c-printable - b-char`, no BOM exclusion). */
  private def isNbJsonAt(input: ParserInput, i: Int): Boolean =
    if !input.isReachable(i) then false
    else
      val ch = input(i)
      if ch == '\t' || (ch >= '\u0020' && ch <= '\uD7FF') || (ch >= '\uE000' && ch <= '\uFFFD') then true
      else if ch >= '\uD800' && ch <= '\uDBFF' then
        input.isReachable(i + 1) && input(i + 1) >= '\uDC00' && input(i + 1) <= '\uDFFF'
      else false

  /** Width of a character at `i`: a surrogate pair counts as two units (§5.1). */
  private def charWidth(input: ParserInput, i: Int): Int =
    if input(i) >= '\uD800' && input(i) <= '\uDBFF' then 2 else 1

  /** §5.4: true at a `b-break` (line feed, carriage return or CRLF). */
  private def isBreakAt(input: ParserInput, i: Int): Boolean =
    input.isReachable(i) && (input(i) == '\n' || input(i) == '\r')

  /** §7.3.1: `nb-double-multi-line(n)` - multi-line double-quoted content.
    *
    * Scanned in one pass: ordinary characters are appended directly, escapes and escaped line breaks are delegated to
    * the grammar rules, and folded breaks drop only the trailing raw white space (§6.5).
    */
  def nbDoubleMultiLine(c: Ctx)(using ctx: P[Any]): P[String] =
    val sb = new StringBuilder
    var current: P[Any] = ctx
    // Start of the trailing run of raw spaces; a folded break drops it.
    var trailingRaw = 0
    var go = true
    while go do
      val i = current.index
      val input = current.input
      val reachable = input.isReachable(i)
      val ch = if reachable then input(i) else '\u0000'
      if !reachable || ch == '"' then go = false
      else if ch == ' ' || ch == '\t' then
        var j = i
        while input.isReachable(j) && (input(j) == ' ' || input(j) == '\t') do j += 1
        if input.isReachable(j) && input(j) == '\\' && isBreakAt(input, j + 1) then
          val escaped = sDoubleEscaped(c)(using current)
          if escaped.isSuccess then
            sb.append(escaped.successValue.asInstanceOf[String])
            trailingRaw = sb.length
            current = escaped
          else go = false
        else
          sb.append(input.slice(i, j))
          current = current.freshSuccessUnit(j)
      else if ch == '\\' then
        if isBreakAt(input, i + 1) then
          val escaped = sDoubleEscaped(c)(using current)
          if escaped.isSuccess then
            trailingRaw = sb.length
            current = escaped
          else go = false
        else
          val escape = nsEscCharValue(using current)
          if escape.isSuccess then
            sb.append(escape.successValue.asInstanceOf[String])
            trailingRaw = sb.length
            current = escape
          else go = false
      else if isBreakAt(input, i) then
        val fold = foldedBreak(c)(using current)
        if fold.isSuccess then
          sb.setLength(trailingRaw)
          sb.append(fold.successValue.asInstanceOf[String])
          trailingRaw = sb.length
          current = fold
        else go = false
      else if isNbJsonAt(input, i) then
        val width = charWidth(input, i)
        sb.append(input.slice(i, i + width))
        trailingRaw = sb.length
        current = current.freshSuccessUnit(i + width)
      else go = false
    current.freshSuccess(sb.toString, current.index)

  /** §7.3.1: `nb-double-one-line` - single-line double-quoted content (keys), scanned in one pass.
    */
  def nbDoubleOneLine(using ctx: P[Any]): P[String] =
    val sb = new StringBuilder
    var current: P[Any] = ctx
    var go = true
    while go do
      val i = current.index
      val input = current.input
      if !input.isReachable(i) || input(i) == '"' then go = false
      else if input(i) == '\\' then
        val escape = nsEscCharValue(using current)
        if escape.isSuccess then
          sb.append(escape.successValue.asInstanceOf[String])
          current = escape
        else go = false
      else if isNbJsonAt(input, i) then
        val width = charWidth(input, i)
        sb.append(input.slice(i, i + width))
        current = current.freshSuccessUnit(i + width)
      else go = false
    current.freshSuccess(sb.toString, current.index)

  /** §7.3.1: `c-double-quoted(n,c)` - a double-quoted scalar node. */
  def cDoubleQuoted(c: Ctx)(using P[Any]): P[Node] =
    if c.style.isKey then P("\"" ~ nbDoubleOneLine ~ "\"").map(v => ScalarNode(v, ScalarStyle.DoubleQuoted))
    else P("\"" ~ nbDoubleMultiLine(c) ~ "\"").map(v => ScalarNode(v, ScalarStyle.DoubleQuoted))

  // 7.3.2. Single-Quoted Style
  /** §7.3.2: `c-quoted-quote` - `''` stands for a single quote. */
  def cQuotedQuote(using P[Any]): P[String] = P("''").map(_ => "'")

  /** §7.3.2: `nb-single-one-line` / `nb-single-multi-line(n)`, scanned in one pass. `''` is an escaped quote; with
    * `foldContext` line breaks fold (dropping trailing white space, §6.5), without it they end the scalar.
    */
  private def scanSingle(foldContext: Option[Ctx])(using ctx: P[Any]): P[String] =
    val sb = new StringBuilder
    var current: P[Any] = ctx
    var go = true
    while go do
      val i = current.index
      val input = current.input
      if !input.isReachable(i) then go = false
      else
        val ch = input(i)
        if ch == '\'' then
          if input.isReachable(i + 1) && input(i + 1) == '\'' then
            sb.append('\'')
            current = current.freshSuccessUnit(i + 2)
          else go = false
        else if ch == '\n' || ch == '\r' then
          foldContext match
            case Some(c) =>
              val fold = foldedBreak(c)(using current)
              if fold.isSuccess then
                var end = sb.length
                while end > 0 && (sb(end - 1) == ' ' || sb(end - 1) == '\t') do end -= 1
                sb.setLength(end)
                sb.append(fold.successValue.asInstanceOf[String])
                current = fold
              else go = false
            case None => go = false
        else if isNbJsonAt(input, i) then
          val width = charWidth(input, i)
          sb.append(input.slice(i, i + width))
          current = current.freshSuccessUnit(i + width)
        else go = false
    current.freshSuccess(sb.toString, current.index)

  /** §7.3.2: `nb-single-one-line` - single-line single-quoted content. */
  def nbSingleLineContent(using P[Any]): P[String] = scanSingle(None)

  /** §7.3.2: `nb-single-multi-line(n)` - multi-line single-quoted content. */
  def nbSingleMultiLine(c: Ctx)(using P[Any]): P[String] = scanSingle(Some(c))

  /** §7.3.2: `c-single-quoted(n,c)` - a single-quoted scalar node. */
  def cSingleQuoted(c: Ctx)(using P[Any]): P[Node] =
    if c.style.isKey then P("'" ~ nbSingleLineContent ~ "'").map(v => ScalarNode(v, ScalarStyle.SingleQuoted))
    else P("'" ~ nbSingleMultiLine(c) ~ "'").map(v => ScalarNode(v, ScalarStyle.SingleQuoted))

  // 7.3.3. Plain Style

  /** §7.3.3: `ns-plain-safe(c)` - plain characters allowed in the context. */
  def nsPlainSafe(c: Ctx)(using P[Any]): P[Unit] = c.style match
    case Style.FlowIn | Style.FlowKey => P(!cFlowIndicator ~ nsChar)
    case _                            => nsChar

  /** §7.3.3: `ns-plain-first(c)` - the first character of a plain scalar. */
  def nsPlainFirst(c: Ctx)(using P[Any]): P[Unit] =
    P((!cIndicator ~ nsChar) | (CharIn("?:\\-") ~ &(nsPlainSafe(c))))

  /** §7.3.3: `ns-plain-char(c)` - a plain scalar character. */
  def nsPlainChar(c: Ctx)(using P[Any]): P[Unit] =
    P((!CharIn(":#") ~ nsPlainSafe(c)) | (":" ~ &(nsPlainSafe(c))))

  /** §7.3.3: `ns-plain-char(c) | "#"` - `#` is attached when not preceded by space. */
  def nsPlainAttached(c: Ctx)(using P[Any]): P[Unit] = P(nsPlainChar(c) | "#")

  /** §7.3.3: `ns-plain-word` - a plain character followed by attached ones. */
  def nsPlainWord(c: Ctx)(using P[Any]): P[Unit] = P(nsPlainChar(c) ~ nsPlainAttached(c).rep)

  /** §5.1/§5.4: `nb-char` at `i` (`c-printable - b-char - c-byte-order-mark`). */
  private def nbCharAt(input: ParserInput, i: Int): Boolean =
    if !input.isReachable(i) then false
    else
      val ch = input(i)
      if ch == '\n' || ch == '\r' || ch == '\uFEFF' then false
      else if ch == '\t' || ch == '\u0085' || (ch >= ' ' && ch <= '~') then true
      else if ch >= '\u00A0' && ch <= '\uD7FF' then true
      else if ch >= '\uE000' && ch <= '\uFFFD' then true
      else if ch >= '\uD800' && ch <= '\uDBFF' then
        input.isReachable(i + 1) && input(i + 1) >= '\uDC00' && input(i + 1) <= '\uDFFF'
      else false

  /** §7.3.3: `ns-plain-safe(c)` at `i`. */
  private def plainSafeAt(input: ParserInput, i: Int, flow: Boolean): Boolean =
    nbCharAt(input, i) && input(i) != ' ' && input(i) != '\t' && !(flow && ",[]{}".contains(input(i)))

  /** §7.3.3: `ns-plain-char(c)` at `i`. */
  private def plainCharAt(input: ParserInput, i: Int, flow: Boolean): Boolean =
    if !input.isReachable(i) then false
    else
      input(i) match
        case ':' => plainSafeAt(input, i + 1, flow)
        case '#' => false
        case _   => plainSafeAt(input, i, flow)

  /** §7.3.3: `ns-plain-char(c) | "#"` at `i`. */
  private def plainAttachedAt(input: ParserInput, i: Int, flow: Boolean): Boolean =
    plainCharAt(input, i, flow) || (input.isReachable(i) && input(i) == '#')

  /** §7.3.3: `ns-plain-word` at `i`; returns the end index or -1. */
  private def plainWordEnd(input: ParserInput, i: Int, flow: Boolean): Int =
    if !plainCharAt(input, i, flow) then -1
    else
      var j = i + charWidth(input, i)
      while plainAttachedAt(input, j, flow) do j += charWidth(input, j)
      j

  /** §7.3.3: `ns-plain-one-line(c)`, scanned in one pass.
    *
    * This is the hand-written form of `ns-plain-first ~ ns-plain-attached.rep ~ (s-white.rep ~ ns-plain-word).rep`: it
    * walks the input with a local index instead of building a parser per character. The grammar is unchanged.
    */
  def nsPlainOneLine(c: Ctx)(using ctx: P[Any]): P[String] =
    val input = ctx.input
    val flow = c.style match
      case Style.FlowIn | Style.FlowKey => true
      case _                            => false

    val start = ctx.index
    val firstOk =
      if !input.isReachable(start) then false
      else
        val ch = input(start)
        if !"-?:,[]{}#&*!|>'\"%@`".contains(ch) then nbCharAt(input, start) && ch != ' ' && ch != '\t'
        else if "?:-".contains(ch) then plainSafeAt(input, start + 1, flow)
        else false
    if !firstOk then ctx.freshFailure()
    else
      var i = start + charWidth(input, start)
      while plainAttachedAt(input, i, flow) do i += charWidth(input, i)
      var continue = true
      while continue do
        var j = i
        while input.isReachable(j) && (input(j) == ' ' || input(j) == '\t') do j += 1
        if j > i then
          val end = plainWordEnd(input, j, flow)
          if end >= 0 then i = end else continue = false
        else continue = false
      ctx.freshSuccess(input.slice(start, i), i)

  /** §7.3.3: a folded continuation line of a multi-line plain scalar, with its words scanned in one pass after the
    * fold.
    */
  def nsPlainNextLine(c: Ctx)(using ctx: P[Any]): P[String] =
    foldedBreak(c).flatMapX: fold =>
      val input = ctx.input
      val flow = c.style match
        case Style.FlowIn | Style.FlowKey => true
        case _                            => false
      val start = ctx.index
      var i = plainWordEnd(input, start, flow)
      if i < 0 then ctx.freshFailure()
      else
        var go = true
        while go do
          var j = i
          while input.isReachable(j) && (input(j) == ' ' || input(j) == '\t') do j += 1
          if j > i then
            val end = plainWordEnd(input, j, flow)
            if end >= 0 then i = end else go = false
          else go = false
        ctx.freshSuccess(fold + input.slice(start, i), i)

  /** §7.3.3: `ns-plain-multi-line(n,c)`.
    *
    * A continuation line must start with a break (after optional white), so at any other character the next-line
    * attempt can only fail and is skipped.
    */
  def nsPlainMultiLine(c: Ctx)(using ctx: P[Any]): P[String] =
    P(nsPlainOneLine(c)).flatMapX: first =>
      val input = ctx.input
      var i = ctx.index
      while input.isReachable(i) && (input(i) == ' ' || input(i) == '\t') do i += 1
      val canContinue = input.isReachable(i) && (input(i) == '\n' || input(i) == '\r')
      (if canContinue then nsPlainNextLine(c).rep else Pass(emptyLines)).map: rest =>
        val sb = new StringBuilder(first)
        rest.foreach(sb.append)
        sb.toString

  /** Shared empty continuation list (the default `Seq.empty` allocates). */
  private val emptyLines: Seq[String] = Vector.empty

  /** §7.3.3: `ns-plain(n,c)` - a plain scalar node. */
  def nsPlain(c: Ctx)(using P[Any]): P[Node] =
    (if c.style.isKey then nsPlainOneLine(c) else nsPlainMultiLine(c)).map(v => ScalarNode(v, ScalarStyle.Plain))

  // 7.4. Flow Collection Styles
  /** §7.4.1: `c-flow-sequence(n,c)` - a flow sequence node. */
  def cFlowSequence(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P("[" ~ sSeparate(c).? ~ nssFlowSeqEntries(c.inStyle(c.style.inFlow)).? ~ "]").map: entries =>
      SequenceNode(entries.map(_.toVector).getOrElse(Vector.empty), CollectionStyle.Flow)

  /** §7.4.1: `ns-s-flow-seq-entries(n,c)` - entries with optional trailing comma.
    *
    * Iterative builder: the grammar is right-recursive, but parsing it recursively retries the whole entry parse at
    * every nesting level. The loop keeps the exact semantics (optional separation is consumed even when no comma
    * follows; a trailing comma is allowed).
    */
  def nssFlowSeqEntries(c: Ctx)(using Session)(using ctx: P[Any]): P[Seq[Node]] =
    nsFlowSeqEntry(c).flatMapX: first =>
      val entries = Vector.newBuilder[Node]
      entries += first
      var current: P[Any] = ctx
      var go = true
      while go do
        val separated = if separationAhead(using current) then sSeparate(c)(using current) else current
        val base = if separated.isSuccess then separated else current
        val comma = base.input.isReachable(base.index) && base.input(base.index) == ','
        if comma then
          val afterCommaStart = base.freshSuccessUnit(base.index + 1)
          val separated2 =
            if separationAhead(using afterCommaStart) then sSeparate(c)(using afterCommaStart) else afterCommaStart
          val afterComma = if separated2.isSuccess then separated2 else afterCommaStart
          val entry = nsFlowSeqEntry(c)(using summon[Session])(using afterComma)
          if entry.isSuccess then
            entries += entry.successValue.asInstanceOf[Node]
            current = entry
          else
            current = afterComma // trailing comma
            go = false
        else
          current = base
          go = false
      current.freshSuccess(entries.result(), current.index)

  /** §7.4.1: `ns-flow-seq-entry(n,c)` - a pair or a node.
    *
    * The node is parsed once; a following `:` value (within the implicit-key limit) turns it into a single-pair
    * mapping. The old form `ns-flow-pair | ns-flow-node` parsed every non-pair element twice.
    */
  def nsFlowSeqEntry(c: Ctx)(using Session)(using P[Any]): P[Node] =
    (if peekChar == '?' then
       ("?" ~ sSeparate(c) ~ nsFlowMapExplicitEntry(c)).map(pair => MappingNode(Vector(pair), CollectionStyle.Flow))
     else Fail) |
      Index.flatMapX: start =>
        nsFlowNode(c).flatMapX { key =>
          val pair =
            if colonAhead then
              (sWhite.rep ~ checkImplicitKey(start) ~ (cnsFlowMapSeparateValue(c) | cnsFlowMapAdjacentValue(c)))
                .map(value => MappingNode(Vector((key, value)), CollectionStyle.Flow))
            else Fail
          pair | Pass(key)
        } | cnsFlowMapEmptyKeyEntry(c).map(pair => MappingNode(Vector(pair), CollectionStyle.Flow))

  /** §7.4.2: `c-flow-mapping(n,c)` - a flow mapping node. */
  def cFlowMapping(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P("{" ~ sSeparate(c).? ~ nssFlowMapEntries(c.inStyle(c.style.inFlow)).? ~ "}").map: entries =>
      MappingNode(entries.map(_.toVector).getOrElse(Vector.empty), CollectionStyle.Flow)

  /** §7.4.2: `ns-s-flow-map-entries(n,c)` - entries with optional trailing comma.
    *
    * Iterative builder with the same semantics as the recursive grammar (see [[nssFlowSeqEntries]]).
    */
  def nssFlowMapEntries(c: Ctx)(using Session)(using ctx: P[Any]): P[Seq[(Node, Node)]] =
    nsFlowMapEntry(c).flatMapX: first =>
      val entries = Vector.newBuilder[(Node, Node)]
      entries += first
      var current: P[Any] = ctx
      var go = true
      while go do
        val separated = if separationAhead(using current) then sSeparate(c)(using current) else current
        val base = if separated.isSuccess then separated else current
        val comma = base.input.isReachable(base.index) && base.input(base.index) == ','
        if comma then
          val afterCommaStart = base.freshSuccessUnit(base.index + 1)
          val separated2 =
            if separationAhead(using afterCommaStart) then sSeparate(c)(using afterCommaStart) else afterCommaStart
          val afterComma = if separated2.isSuccess then separated2 else afterCommaStart
          val entry = nsFlowMapEntry(c)(using summon[Session])(using afterComma)
          if entry.isSuccess then
            entries += entry.successValue.asInstanceOf[(Node, Node)]
            current = entry
          else
            current = afterComma // trailing comma
            go = false
        else
          current = base
          go = false
      current.freshSuccess(entries.result(), current.index)

  /** §7.4.2: `ns-flow-map-entry(n,c)` - explicit or implicit entry. */
  def nsFlowMapEntry(c: Ctx)(using Session)(using P[Any]): P[(Node, Node)] =
    P(
      (if peekChar == '?' then "?" ~ sSeparate(c) ~ nsFlowMapExplicitEntry(c) else Fail) | nsFlowMapImplicitEntry(c)
    )

  /** §7.4.2: `ns-flow-map-explicit-entry(n,c)`. */
  def nsFlowMapExplicitEntry(c: Ctx)(using Session)(using P[Any]): P[(Node, Node)] =
    P(nsFlowMapImplicitEntry(c) | (eNode ~ eNode))

  /** §7.4.2: `ns-flow-map-implicit-entry(n,c)`, dispatched where the starts are disjoint (JSON-style nodes start with
    * `[`, `{`, `'` or `"`).
    */
  def nsFlowMapImplicitEntry(c: Ctx)(using Session)(using ctx: P[Any]): P[(Node, Node)] =
    peekChar match
      case '[' | '{' | '\'' | '"' => cnsFlowMapJsonKeyEntry(c)
      case '*'                    => nsFlowMapYamlEntry(c)
      case ':'                    => P(nsFlowMapYamlEntry(c) | cnsFlowMapEmptyKeyEntry(c))
      // Only properties can put a JSON-style key behind a non-JSON start, so other starts try the YAML
      // key first: the JSON key entry could only fail after building its parser.
      case '&' | '!' => P(cnsFlowMapJsonKeyEntry(c) | nsFlowMapYamlEntry(c) | cnsFlowMapEmptyKeyEntry(c))
      case _         => P(nsFlowMapYamlEntry(c) | cnsFlowMapJsonKeyEntry(c) | cnsFlowMapEmptyKeyEntry(c))

  /** §7.4.2: an implicit key may span at most 1024 characters before its `:`. */
  def checkImplicitKey(start: Int)(using ctx: P[Any]): P[Unit] =
    if ctx.index - start > 1024 then ctx.freshFailure()
    else ctx.freshSuccessUnit()

  /** §7.4.2: `ns-flow-map-yaml-key-entry(n,c)`. */
  def nsFlowMapYamlEntry(c: Ctx)(using Session)(using P[Any]): P[(Node, Node)] =
    Index.flatMapX: start =>
      nsFlowYamlNode(c).flatMapX: key =>
        (sSeparate(c).? ~ checkImplicitKey(start) ~ cnsFlowMapSeparateValue(c)).map(value => (key, value)) |
          eNode.map(value => (key, value))

  /** §7.4.2: `c-ns-flow-map-empty-key-entry(n,c)`. */
  def cnsFlowMapEmptyKeyEntry(c: Ctx)(using Session)(using P[Any]): P[(Node, Node)] =
    P(eNode ~ cnsFlowMapSeparateValue(c))

  /** §7.4.2: `c-ns-flow-map-separate-value(n,c)` - `:` separated value. */
  def cnsFlowMapSeparateValue(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P(":" ~ !nsPlainSafe(c) ~ ((sSeparate(c) ~ nsFlowNode(c)) | eNode))

  /** §7.4.2: `c-ns-flow-map-json-key-entry(n,c)`. */
  def cnsFlowMapJsonKeyEntry(c: Ctx)(using Session)(using P[Any]): P[(Node, Node)] =
    Index.flatMapX: start =>
      cFlowJsonNode(c).flatMapX: key =>
        (sSeparate(c).? ~ checkImplicitKey(start) ~ cnsFlowMapAdjacentValue(c)).map(value => (key, value)) |
          eNode.map(value => (key, value))

  /** §7.4.2: `c-ns-flow-map-adjacent-value(n,c)` - value right after `:`. */
  def cnsFlowMapAdjacentValue(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P(":" ~ ((sSeparate(c).? ~ nsFlowNode(c)) | eNode))

  /** §7.4.3: `ns-flow-pair(n,c)` - a single-pair mapping, as a node. */
  def nsFlowPair(c: Ctx)(using Session)(using P[Any]): P[Node] =
    ((if peekChar == '?' then "?" ~ sSeparate(c) ~ nsFlowMapExplicitEntry(c) else Fail) | nsFlowPairEntry(c)).map:
      pair => MappingNode(Vector(pair), CollectionStyle.Flow)

  /** §7.4.3: `ns-flow-pair-entry(n,c)`, dispatched like [[nsFlowMapImplicitEntry]].
    */
  def nsFlowPairEntry(c: Ctx)(using Session)(using ctx: P[Any]): P[(Node, Node)] =
    peekChar match
      case '[' | '{' | '\'' | '"' => cnsFlowPairJsonKeyEntry(c)
      case '*'                    => nsFlowPairYamlKeyEntry(c)
      case ':'                    => P(nsFlowPairYamlKeyEntry(c) | cnsFlowMapEmptyKeyEntry(c))
      case '&' | '!' => P(cnsFlowPairJsonKeyEntry(c) | nsFlowPairYamlKeyEntry(c) | cnsFlowMapEmptyKeyEntry(c))
      case _         => P(nsFlowPairYamlKeyEntry(c) | cnsFlowPairJsonKeyEntry(c) | cnsFlowMapEmptyKeyEntry(c))

  /** §7.4.3: `ns-flow-pair-yaml-key-entry(n,c)`. */
  def nsFlowPairYamlKeyEntry(c: Ctx)(using Session)(using P[Any]): P[(Node, Node)] =
    Index.flatMapX: start =>
      nssImplicitYamlKey(c).flatMapX: key =>
        (checkImplicitKey(start) ~ cnsFlowMapSeparateValue(c)).map(value => (key, value))

  /** §7.4.3: `c-ns-flow-pair-json-key-entry(n,c)`. */
  def cnsFlowPairJsonKeyEntry(c: Ctx)(using Session)(using P[Any]): P[(Node, Node)] =
    P(csImplicitJsonKey(c) ~ cnsFlowMapAdjacentValue(c))

  /** §7.4.3: `ns-s-implicit-yaml-key(c)` - a YAML key, limited to one line.
    */
  def nssImplicitYamlKey(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P(withIndent(c, Int.MinValue)(nsFlowYamlNode(_)) ~ sWhite.rep)

  /** §7.4.3: `c-s-implicit-json-key(c)` - a JSON key, limited to one line. */
  def csImplicitJsonKey(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P(withIndent(c, Int.MinValue)(cFlowJsonNode(_)) ~ sWhite.rep)

  // 7.5. Flow Nodes
  /** §7.5: `ns-flow-yaml-content(n,c)`. */
  def nsFlowYamlContent(c: Ctx)(using P[Any]): P[Node] = nsPlain(c)

  /** §7.5: `c-flow-json-content(n,c)`, dispatched on the first character (`[`, `{`, `'` and `"` are disjoint starts).
    */
  def cFlowJsonContent(c: Ctx)(using Session)(using ctx: P[Any]): P[Node] =
    peekChar match
      case '['  => cFlowSequence(c)
      case '{'  => cFlowMapping(c)
      case '\'' => cSingleQuoted(c)
      case '"'  => cDoubleQuoted(c)
      case _    => ctx.freshFailure()

  /** §7.5: `ns-flow-content(n,c)`: plain content unless the first character can only start a JSON-style node.
    */
  def nsFlowContent(c: Ctx)(using Session)(using ctx: P[Any]): P[Node] =
    peekChar match
      case '[' | '{' | '\'' | '"' => cFlowJsonContent(c)
      case _                      => nsFlowYamlContent(c)

  /** §7.5: `ns-flow-yaml-node(n,c)`, dispatched on alias/properties starts. */
  def nsFlowYamlNode(c: Ctx)(using Session)(using ctx: P[Any]): P[Node] =
    peekChar match
      case '*'       => cnsAliasNode
      case '&' | '!' =>
        cnsProperties(c).flatMapX: props =>
          ((sSeparate(c) ~ nsFlowYamlContent(c)) | eScalar).map(node => attachProperties(Some(props), node))
      case _ => nsFlowYamlContent(c)

  /** §7.5: `c-flow-json-node(n,c)`. */
  def cFlowJsonNode(c: Ctx)(using Session)(using P[Any]): P[Node] =
    marked:
      P((cnsProperties(c) ~ sSeparate(c)).? ~ cFlowJsonContent(c)).map: parsed =>
        attachProperties(parsed._1, parsed._2)

  /** §7.5: `ns-flow-node(n,c)`, dispatched on alias/properties starts. */
  def nsFlowNode(c: Ctx)(using Session)(using ctx: P[Any]): P[Node] =
    marked:
      peekChar match
        case '*'       => cnsAliasNode
        case '&' | '!' =>
          cnsProperties(c).flatMapX: props =>
            ((sSeparate(c) ~ nsFlowContent(c)) | eScalar).map(node => attachProperties(Some(props), node))
        case _ => nsFlowContent(c)

  // State helpers: a new Ctx is only visible to parsers built inside `f`.
  /** Runs `f` with a modified indentation context (parser state helper). */
  def withIndent[T](c: Ctx, next: Int)(f: Ctx => P[T])(using P[Any]): P[T] =
    if next == c.indent then f(c) else f(c.copy(indent = next))

package cua.li.ti.yaml.parser

import cua.li.ti.yaml.graph.*
import cua.li.ti.yaml.model.*

import fastparse.*
import fastparse.NoWhitespace.*

/** Comments consumed by a separator rule: an inline comment trailing the previous content, plus full-line comments
  * leading the next.
  */
private[parser] final case class SeparatorComments(inline: Option[Comment], lines: Vector[Comment])

private[parser] object SeparatorComments:
  /** Shared value for a separator without comments, reused when comments are not preserved. */
  val empty: SeparatorComments = SeparatorComments(None, Vector.empty)

trait Structures extends Characters:
  // 6.1. Indentation Spaces
  // Dynamic indentation is implemented as custom parser functions (the
  // FastParse 3 idiom) instead of fastparse-0.x Parser subclasses.
  /** Counts the spaces at the current position without consuming them. */
  private def spacesAhead(using ctx: P[Any]): Int =
    var i = ctx.index
    while ctx.input.isReachable(i) && ctx.input(i) == ' ' do i += 1
    i - ctx.index

  /** §6.1: `s-indent(n)` - exactly `n` space characters. */
  def sIndent(c: Ctx)(using ctx: P[Any]): P[Unit] =
    val required = math.max(c.indent, 0)
    if spacesAhead >= required then ctx.freshSuccessUnit(ctx.index + required)
    else ctx.freshFailure()

  /** §6.1: `s-indent(<n)` - fewer than `n` spaces. */
  def sIndentLT(c: Ctx)(using ctx: P[Any]): P[Unit] =
    val available = spacesAhead
    val limit = if c.indent < 0 then available else math.max(c.indent - 1, 0)
    ctx.freshSuccessUnit(ctx.index + math.min(available, limit))

  /** §6.1: `s-indent(<=n)` - at most `n` spaces. */
  def sIndentLE(c: Ctx)(using ctx: P[Any]): P[Unit] =
    val available = spacesAhead
    val limit = if c.indent < 0 then available else c.indent
    ctx.freshSuccessUnit(ctx.index + math.min(available, limit))

  // 6.2. Separation Spaces
  /** §6.2: `s-separate-in-line` - white space, including none. */
  def sSeparateInLine(using P[Any]): P[Unit] = P(sWhite.rep(1))

  /** §5.5: a run of `s-white` scanned in one pass: returns its length and whether it contains a tab. Callers only need
    * those two facts, so no capture slice is built.
    */
  def sWhiteRun(min: Int = 1)(using ctx: P[Any]): P[(Int, Boolean)] =
    val input = ctx.input
    val start = ctx.index
    var i = start
    var hasTab = false
    while input.isReachable(i) && (input(i) == ' ' || input(i) == '	') do
      if input(i) == '	' then hasTab = true
      i += 1
    if i - start < min then ctx.freshFailure()
    else ctx.freshSuccess((i - start, hasTab), i)

  // 6.3. Line Prefixes
  /** §6.3: `s-line-prefix(n,c)` - indentation at the start of a line. */
  def sLinePrefix(c: Ctx)(using P[Any]): P[Unit] = c.style match
    case Style.BlockOut | Style.BlockIn => sBlockLinePrefix(c)
    case _                              => sFlowLinePrefix(c)

  /** §6.3: `s-block-line-prefix(n)` - block context line prefix. */
  def sBlockLinePrefix(c: Ctx)(using P[Any]): P[Unit] = sIndent(c)

  /** §6.3: `s-flow-line-prefix(n)` - flow context line prefix (indent + separation). */
  def sFlowLinePrefix(c: Ctx)(using P[Any]): P[Unit] = P(sIndent(c) ~ sWhite.rep)

  // 6.4. Empty Lines
  /** §6.4: `l-empty(n,c)` - an empty line, normalized to a line feed. */
  def lEmpty(c: Ctx)(using P[Any]): P[String] =
    P((sLinePrefix(c) ~ bAsLineFeed) | (sIndentLT(c) ~ bAsLineFeed))

  // 6.5. Line Folding
  /** Folds a line break in flow context: one break becomes a space, n breaks become n-1 newlines.
    *
    * §6.5: `b-l-folded(n,c)` with the surrounding line prefix - one break folds to a space, `n` breaks to `n - 1`
    * newlines.
    */
  def foldedBreak(c: Ctx)(using P[Any]): P[String] =
    P(sWhite.rep ~ bNonContent ~ (lEmpty(c) ~ Pass(1)).rep ~ !cForbidden ~ sFlowLinePrefix(c)).map: empties =>
      if empties.isEmpty then " " else "\n" * empties.length

  /** Same folding, for block scalars (no line prefix consumption).
    *
    * §6.5: same folding as [[foldedBreak]] but for block scalars, where the line prefix is handled by the caller.
    */
  def blockFoldedBreak(c: Ctx)(using P[Any]): P[String] =
    P(bNonContent ~ (lEmpty(c) ~ Pass(1)).rep).map: empties =>
      if empties.isEmpty then " " else "\n" * empties.length

  // 6.6. Comments
  /** §6.6: the end index of `nb-comment` text after a `#` at the current index, or -1 without a `#`. */
  private def nbCommentEnd(using ctx: P[Any]): Int =
    val input = ctx.input
    if !input.isReachable(ctx.index) || input(ctx.index) != '#' then -1
    else
      var i = ctx.index + 1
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
      i

  /** §6.6: `nb-comment` - comment text up to the line break, captured without its `#` marker.
    */
  def cnbCommentTextC(using ctx: P[Any]): P[Comment] =
    val end = nbCommentEnd
    if end < 0 then ctx.freshFailure()
    else ctx.freshSuccess(Comment(ctx.input.slice(ctx.index + 1, end)), end)

  /** §6.6: `nb-comment`, text discarded without building the comment string. */
  def cnbCommentText(using ctx: P[Any]): P[Unit] =
    val end = nbCommentEnd
    if end < 0 then ctx.freshFailure()
    else ctx.freshSuccessUnit(end)

  /** §6.6: `b-comment` - a break or the end of input. */
  def bComment(using P[Any]): P[Unit] = P(bNonContent | End)

  /** Succeeds only at the beginning of a line. This is the single positional helper kept from the old lookbehind
    * design: comments are only allowed there (or after explicit whitespace, handled by sbComment).
    */
  def startOfLine(using ctx: P[Any]): P[Unit] =
    val i = ctx.index
    if i == 0 || ctx.input(i - 1) == '\n' || ctx.input(i - 1) == '\r' then ctx.freshSuccessUnit()
    else ctx.freshFailure()

  /** §6.6: `s-b-comment` - separation followed by an optional comment. */
  def sbCommentC(using s: Session)(using P[Any]): P[Option[Comment]] =
    if s.preserveComments then P((sWhite.rep(1) ~ cnbCommentTextC.?).? ~ bComment).map(_.flatten)
    else P(sbComment ~ Pass(None))

  /** §6.6: `s-b-comment`, comment discarded. */
  def sbComment(using P[Any]): P[Unit] = P((sWhite.rep(1) ~ cnbCommentText.?).? ~ bComment)

  /** §6.6: `l-comment` - a comment occupying its own line. */
  def lCommentC(using s: Session)(using P[Any]): P[Option[Comment]] =
    if s.preserveComments then P(startOfLine ~ sWhite.rep ~ cnbCommentTextC.? ~ bNonContent)
    else P(lComment ~ Pass(None))

  /** §6.6: `l-comment`, comment discarded.
    *
    * The indentation is scanned in one pass: after a white run, the line must hold a comment (`#`) or be blank, so
    * anything else cannot match and the rule fails without walking the white one character at a time.
    */
  def lComment(using ctx: P[Any]): P[Unit] =
    val input = ctx.input
    val start = ctx.index
    if start != 0 && input(start - 1) != '\n' && input(start - 1) != '\r' then ctx.freshFailure()
    else
      var i = start
      while input.isReachable(i) && (input(i) == ' ' || input(i) == '\t') do i += 1
      if input.isReachable(i) && input(i) != '#' && input(i) != '\n' && input(i) != '\r' then ctx.freshFailure()
      else ctx.freshSuccessUnit(i).flatMapX(_ => P(cnbCommentText.? ~ bNonContent))

  // 6.7. Separation Lines
  /** §6.7: `s-l-comments` - separation lines and comments. The inline comment trails the previous content; the full
    * lines lead the next.
    */
  def sLCommentsC(using s: Session)(using P[Any]): P[SeparatorComments] =
    if s.preserveComments then
      P((sbCommentC | Pass(None)) ~ lCommentC.rep).map:
        case (inline, lines) =>
          SeparatorComments(inline, lines.flatten.toVector)
    else P((sbComment | Pass(())) ~ lComment.rep).map(_ => SeparatorComments.empty)

  /** §6.7: `s-l-comments`, comments discarded. */
  def sLComments(using P[Any]): P[Unit] = P(sbComment ~ lComment.rep)

  // Comment attachment (§6.6). Attaching is a no-op unless
  // FormatOptions.preserveComments is set, so the default parse is unchanged.

  /** Prepends leading comments to a node. */
  def leadingComments(node: Node, leading: Vector[Comment])(using s: Session): Node =
    if leading.isEmpty || !s.preserveComments then node
    else node.withComments(node.comments.copy(leading = leading ++ node.comments.leading))

  /** Sets the inline comment of a node; an earlier one becomes a trailing line. */
  def inlineComment(node: Node, inline: Option[Comment])(using s: Session): Node =
    inline match
      case Some(c) if s.preserveComments =>
        val previous = node.comments.inline.toVector
        node.withComments(node.comments.copy(inline = Some(c), trailing = node.comments.trailing ++ previous))
      case _ => node

  /** Appends full-line comments after a node. */
  def trailingComments(node: Node, trailing: Vector[Comment])(using s: Session): Node =
    if trailing.isEmpty || !s.preserveComments then node
    else node.withComments(node.comments.copy(trailing = node.comments.trailing ++ trailing))

  /** §6.7: `s-separate(n,c)` - separation space in the current context. */
  def sSeparate(c: Ctx)(using P[Any]): P[Unit] = c.style match
    case Style.BlockKey | Style.FlowKey => sSeparateInLine
    case _                              => sSeparateLines(c)

  /** §6.7: `s-separate-lines(n)` - separation that may span lines.
    *
    * Fast paths for the common cases, exact by the grammar: at a character that can start neither a white run nor a
    * break, both alternatives fail; after a white run followed by content, the comment branch cannot match (`b-comment`
    * needs a break or the end), so the result is exactly the in-line separation.
    */
  def sSeparateLines(c: Ctx)(using ctx: P[Any]): P[Unit] =
    val input = ctx.input
    val start = ctx.index
    var i = start
    while input.isReachable(i) && (input(i) == ' ' || input(i) == '\t') do i += 1
    if i == start && input.isReachable(i) && input(i) != '\n' && input(i) != '\r' then ctx.freshFailure()
    else if i > start && input.isReachable(i) && input(i) != '#' && input(i) != '\n' && input(i) != '\r' then
      ctx.freshSuccessUnit(i)
    else P((sbComment ~ !cForbidden ~ lComment.rep ~ sFlowLinePrefix(c)) | sSeparateInLine)

  // 6.8. Directives
  /** §6.8: `l-directive` - a `%` directive line. */
  def lDirective(c: Ctx)(using P[Any]): P[YamlDirective] = P(
    "%" ~/ (nsYamlDirective | nsTagDirective | nsReservedDirective) ~ sLComments
  )

  /** §6.8.1: `ns-reserved-directive` - ignored by conforming parsers. */
  def nsReservedDirective(using P[Any]): P[YamlDirective] =
    P(nsDirectiveName.! ~ (sSeparateInLine ~ nsDirectiveParameter.!).rep).map:
      case (name, params) =>
        YamlDirectiveReserved(name, params)

  /** §6.8.1: `ns-directive-name`. */
  def nsDirectiveName(using P[Any]): P[Unit] = P(nsChar.rep(1))

  /** §6.8.1: `ns-directive-parameter`. */
  def nsDirectiveParameter(using P[Any]): P[Unit] = P(nsChar.rep(1))

  /** §6.8.2: `ns-yaml-directive`. */
  def nsYamlDirective(using P[Any]): P[YamlDirective] =
    P("YAML" ~ sSeparateInLine ~/ nsYamlVersion.!).map(YamlDirectiveVersion.apply)

  /** §6.8.2: `ns-yaml-version`. */
  def nsYamlVersion(using P[Any]): P[Unit] = P(CharsWhileIn("0-9", 1) ~ "." ~ CharsWhileIn("0-9", 1))

  /** §6.8.2: `ns-tag-directive`. */
  def nsTagDirective(using P[Any]): P[YamlDirective] =
    P("TAG" ~ sSeparateInLine ~/ cTagHandle.! ~ sSeparateInLine ~ nsTagPrefix.!).map(YamlDirectiveTag.apply)

  /** §6.8.2: `c-tag-handle`. */
  def cTagHandle(using P[Any]): P[Unit] = P(cNamedTagHandle | cSecondaryTagHandle | cPrimaryTagHandle)

  /** §6.8.2: `c-primary-tag-handle` (`!`). */
  def cPrimaryTagHandle(using P[Any]): P[Unit] = P("!")

  /** §6.8.2: `c-secondary-tag-handle` (`!!`). */
  def cSecondaryTagHandle(using P[Any]): P[Unit] = P("!!")

  /** §6.8.2: `c-named-tag-handle` (`!word!`). */
  def cNamedTagHandle(using P[Any]): P[Unit] = P("!" ~ nsWordChar.rep(1) ~ "!")

  /** §6.8.2: `ns-tag-prefix`. */
  def nsTagPrefix(using P[Any]): P[Unit] = P(cnsLocalTagPrefix | nsGlobalTagPrefix)

  /** §6.8.2: `c-ns-local-tag-prefix`. */
  def cnsLocalTagPrefix(using P[Any]): P[Unit] = P("!" ~ nsUriChar.rep)

  /** §6.8.2: `ns-global-tag-prefix`. */
  def nsGlobalTagPrefix(using P[Any]): P[Unit] = P(nsTagChar ~ nsUriChar.rep)

  // 6.9. Node Properties
  /** §6.9: `c-ns-properties(n,c)` - tag and/or anchor in either order. */
  def cnsProperties(c: Ctx)(using Session)(using P[Any]): P[(Option[YamlTag], Option[String])] =
    P(
      (cnsTagProperty ~ (sSeparateInLine ~ cnsAnchorProperty).?).map { case (tag, anchor) => (Some(tag), anchor) } |
        (cnsAnchorProperty ~ (sSeparateInLine ~ cnsTagProperty).?).map { case (anchor, tag) => (tag, Some(anchor)) }
    )

  /** §6.9.1: `c-ns-tag-property` - verbatim, shorthand or non-specific. */
  def cnsTagProperty(using s: Session)(using P[Any]): P[YamlTag] =
    P(
      cVerbatimTag.map(YamlVerbatimTag.apply) |
        cnsShorthandTag.filter { case (handle, _) => s.tagContext.isDefined(handle) }.map { case (handle, suffix) =>
          YamlVerbatimTag(decodeTagUri(s.tagContext.prefix(handle) + suffix))
        } |
        cNonSpecificTag.map(_ => YamlNonSpecificTag: YamlTag)
    )

  /** §6.9.1: `c-verbatim-tag`. */
  def cVerbatimTag(using P[Any]): P[String] = P("!<" ~ nsUriChar.rep(1).! ~ ">")

  /** §6.9.1: `c-ns-shorthand-tag`. */
  def cnsShorthandTag(using P[Any]): P[(String, String)] = P(cTagHandle.! ~ nsTagChar.rep(1).!)

  /** §6.9.1: `c-non-specific-tag` (`!`). */
  def cNonSpecificTag(using P[Any]): P[Unit] = P("!")

  /** Decodes URI percent-escapes (UTF-8) in tag shorthands. */
  private def decodeTagUri(value: String): String =
    val out = new StringBuilder
    var i = 0
    while i < value.length do
      if value(i) == '%' && i + 2 < value.length then
        val bytes = scala.collection.mutable.ArrayBuffer.empty[Byte]
        while i + 2 < value.length && value(i) == '%' do
          bytes += Integer.parseInt(value.substring(i + 1, i + 3), 16).toByte
          i += 3
        out.append(new String(bytes.toArray, java.nio.charset.StandardCharsets.UTF_8))
      else
        out.append(value(i))
        i += 1
    out.toString

  /** §6.9.2: `c-ns-anchor-property`. */
  def cnsAnchorProperty(using P[Any]): P[String] = P("&" ~ nsAnchorName.!)

  /** §6.9.2: `ns-anchor-char`. */
  def nsAnchorChar(using P[Any]): P[Unit] = P(!cFlowIndicator ~ nsChar)

  /** §6.9.2: `ns-anchor-name`. */
  def nsAnchorName(using P[Any]): P[String] = P(nsAnchorChar.rep(1).!)

  /** Attaches parsed tag/anchor properties to a node (`c-ns-properties`). */
  def attachProperties(props: Option[(Option[YamlTag], Option[String])], node: Node): Node =
    props match
      case None                => node
      case Some((tag, anchor)) => node.withProperties(tag, anchor)

  /** Captures the current index as the source mark of a node, keeping an inner (more precise) mark when there is one.
    *
    * Applied at the node entry points, it marks every node the parser builds without touching each construction site.
    */
  def marked(rule: => P[Node])(using ctx: P[Any]): P[Node] =
    val start = ctx.index
    rule.map(node => node.withMark(Some(Mark(start))))

  // 9.1. Document markers (needed by the plain-scalar folding guard)
  /** §9.1.4: `c-directives-end` (`---`). */
  def cDirectivesEnd(using P[Any]): P[Unit] = P("---" ~ &(bChar | sWhite | End))

  /** §9.1.4: `c-document-end` (`...`). */
  def cDocumentEnd(using P[Any]): P[Unit] = P("..." ~ &(bChar | sWhite | End))

  /** §9.1.4: guard against `---`/`...` appearing where content is expected. */
  def cForbidden(using P[Any]): P[Unit] = P((cDirectivesEnd | cDocumentEnd) ~ (bChar | sWhite | End))

package cua.li.ti.yaml.parser

import cua.li.ti.yaml.graph.*

import fastparse.*
import fastparse.NoWhitespace.*

trait BlockStyles extends FlowStyles:

  // 8.1. Block Scalar Styles
  // 8.1.1. Block Scalar Headers

  /** Scans ahead (without consuming) for the indentation of the first non-empty line. This is a lookahead helper, not
    * lookbehind. Returns None when there is no content line of this block scalar, and fails when a leading empty line
    * is more indented than the first non-empty line (an error per the spec).
    *
    * §8.1.1.1: auto-detects the content indentation of a block scalar from its first non-empty line (lookahead, no
    * consumption).
    */
  def detectedIndent(parent: Ctx)(using ctx: P[Any]): P[Option[Int]] =
    val input = ctx.input
    var i = ctx.index
    var spaces = 0
    var maxEmpty = -1
    var found = -1
    var contentChar = '\u0000'
    while found < 0 && input.isReachable(i) do
      input(i) match
        case ' ' =>
          spaces += 1
          i += 1
        case '\r' | '\n' =>
          if spaces > maxEmpty then maxEmpty = spaces
          spaces = 0
          i += 1
          if input(i - 1) == '\r' && input.isReachable(i) && input(i) == '\n' then i += 1
        case ch =>
          found = spaces
          contentChar = ch
    if found >= 0 && maxEmpty > found then ctx.freshFailure()
    else if found >= 0 && contentChar == '\t' && found <= parent.indent then ctx.freshFailure()
    else if found > parent.indent then ctx.freshSuccess(Some(found), ctx.index)
    else ctx.freshSuccess(None, ctx.index)

  /** §8.1.1.1: `c-b-block-header(m,t)` - indentation and chomping indicators followed by a comment.
    */
  def cbBlockHeader(c: Ctx)(using P[Any]): P[(Option[Int], Option[Chomp])] =
    headerIndicators(c).flatMapX(header => sbComment.map(_ => header))

  /** §8.1.1.1: the optional indentation/chomping indicators in either order. */
  def headerIndicators(c: Ctx)(using P[Any]): P[(Option[Int], Option[Chomp])] =
    P(
      cIndentationIndicator(c).flatMapX(i => cChompingIndicator(c).map(ch => (Some(i), Some(ch)))) |
        cChompingIndicator(c).flatMapX(ch => cIndentationIndicator(c).?.map(i => (i, Some(ch)))) |
        Pass((None, None))
    )

  /** §8.1.1.1: `c-indentation-indicator(m)`. */
  def cIndentationIndicator(c: Ctx)(using P[Any]): P[Int] =
    P(CharIn("1-9").!).map(d => math.max(c.indent, 0) + d.toInt)

  /** §8.1.1.1: `c-chomping-indicator(t)`. */
  def cChompingIndicator(c: Ctx)(using P[Any]): P[Chomp] =
    P(("-".map(_ => Chomp.Strip)) | ("+".map(_ => Chomp.Keep)) | Pass(Chomp.Clip))

  // 8.1.2. Block Scalar Content
  /** §8.1.1.1: `b-chomped-last(t)` - the last line break, honoring chomping. */
  def bChompedLast(c: Ctx)(using P[Any]): P[String] = c.chomp match
    case Chomp.Strip => P(bNonContent.map(_ => "") | End.map(_ => ""))
    case _           => P(bAsLineFeed | End.map(_ => ""))

  /** §8.1.1.1: comments trailing a block scalar on less-indented lines. */
  def lTrailComments(c: Ctx)(using P[Any]): P[Unit] =
    P(sIndentLT(c) ~ cnbCommentText ~ bComment ~ lComment.rep)

  /** §8.1.1.1: `l-chomped-empty(n,t)` - empty lines after the content. */
  def lChompedEmpty(c: Ctx)(using P[Any]): P[String] = c.chomp match
    case Chomp.Keep =>
      P((sSpace.rep ~ bAsLineFeed).rep ~ lTrailComments(c).?).map(_.mkString)
    case _ =>
      P((sSpace.rep ~ bNonContent).rep ~ lTrailComments(c).?).map(_ => "")

  /** A document marker at column 0 ends even a zero-indented block scalar (§8.1.1.1, §9.1.4).
    */
  def contentMarkerGuard(c: Ctx)(using P[Any]): P[Unit] =
    if c.indent == 0 then !cForbidden else Pass

  /** §8.1.1.2: `l-nb-literal-text(n)` - one line of literal content. */
  def lnbLiteralText(c: Ctx)(using P[Any]): P[String] =
    P(lEmpty(c).rep.map(_.mkString) ~ sIndent(c) ~ contentMarkerGuard(c) ~ nbCharRun(1)).map:
      case (empties, text) =>
        empties + text

  /** §8.1.1.2: `l-literal-content(n,t)` - the literal block scalar content. */
  def lLiteralContent(c: Ctx)(using P[Any]): P[ScalarNode] =
    lnbLiteralText(c).flatMapX { first =>
      (bAsLineFeed ~ lnbLiteralText(c)).rep.flatMapX: rest =>
        bChompedLast(c).flatMapX: last =>
          lChompedEmpty(c).map: empty =>
            val sb = new StringBuilder(first)
            rest.foreach { case (br, line) => sb.append(br).append(line) }
            sb.append(last).append(empty)
            ScalarNode(sb.toString, ScalarStyle.Literal)
    } | lChompedEmpty(c).map(empty => ScalarNode(empty, ScalarStyle.Literal))

  /** §8.1.1.2: `s-nb-folded-text(n)` - a non-spaced folded line. */
  def snbFoldedText(c: Ctx)(using P[Any]): P[String] =
    P(sIndent(c) ~ contentMarkerGuard(c) ~ nsChar.! ~ nbCharRun()).map { case (first, rest) => first + rest }

  /** §8.1.1.2: `l-nb-folded-lines(n)` - folded lines joined by folding. */
  def lnbFoldedLines(c: Ctx)(using P[Any]): P[String] =
    P(snbFoldedText(c) ~ (blockFoldedBreak(c) ~ snbFoldedText(c)).rep).map:
      case (first, rest) =>
        val sb = new StringBuilder(first)
        rest.foreach { case (fold, line) => sb.append(fold).append(line) }
        sb.toString

  /** §8.1.1.2: `s-nb-spaced-text(n)` - a more-indented (spaced) line. */
  def snbSpacedText(c: Ctx)(using P[Any]): P[String] =
    P(sIndent(c) ~ sWhite.! ~ nbCharRun()).map { case (space, rest) => space + rest }

  /** §8.1.1.2: `b-l-spaced(n)` - a break plus empty lines before a spaced line. */
  def blSpaced(c: Ctx)(using P[Any]): P[String] =
    P(bAsLineFeed ~ lEmpty(c).rep.map(_.mkString)).map { case (br, empties) => br + empties }

  /** §8.1.1.2: `l-nb-spaced-lines(n)` - more-indented lines are kept literally. */
  def lnbSpacedLines(c: Ctx)(using P[Any]): P[String] =
    P(snbSpacedText(c) ~ (blSpaced(c) ~ snbSpacedText(c)).rep).map:
      case (first, rest) =>
        val sb = new StringBuilder(first)
        rest.foreach { case (prefix, line) => sb.append(prefix).append(line) }
        sb.toString

  /** §8.1.1.2: `l-nb-same-lines(n)` - folded or spaced lines after empty lines. */
  def lnbSameLines(c: Ctx)(using P[Any]): P[String] =
    P(lEmpty(c).rep.map(_.mkString) ~ (lnbFoldedLines(c) | lnbSpacedLines(c))).map:
      case (empties, line) =>
        empties + line

  /** §8.1.1.2: `l-nb-diff-lines(n)` - a run of same-indentation lines. */
  def lnbDiffLines(c: Ctx)(using P[Any]): P[String] =
    P(lnbSameLines(c) ~ (bAsLineFeed ~ lnbSameLines(c)).rep).map:
      case (first, rest) =>
        val sb = new StringBuilder(first)
        rest.foreach { case (br, line) => sb.append(br).append(line) }
        sb.toString

  /** §8.1.1.2: `l-folded-content(n,t)` - the folded block scalar content. */
  def lFoldedContent(c: Ctx)(using P[Any]): P[ScalarNode] =
    P((lnbDiffLines(c) ~ bChompedLast(c)).? ~ lChompedEmpty(c)).map:
      case (Some((lines, last)), empty) => ScalarNode(lines + last + empty, ScalarStyle.Folded)
      case (None, empty)                => ScalarNode(empty, ScalarStyle.Folded)

  /** §8.1.1.2: `c-l+literal(n)` - `|` block scalar. */
  def clLiteral(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P("|" ~/ cbBlockHeader(c)).flatMapX:
      case (indicator, chomp) =>
        blockScalarContent(c, indicator, chomp.getOrElse(Chomp.Clip), folded = false)

  /** §8.1.1.2: `c-l+folded(n)` - `>` block scalar. */
  def clFolded(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P(">" ~/ cbBlockHeader(c)).flatMapX:
      case (indicator, chomp) =>
        blockScalarContent(c, indicator, chomp.getOrElse(Chomp.Clip), folded = true)

  /** §8.1.1.2: dispatches to literal/folded content once the indentation is known (explicit indicator or
    * auto-detected).
    */
  def blockScalarContent(parent: Ctx, indicator: Option[Int], chomp: Chomp, folded: Boolean)(using P[Any]): P[Node] =
    indicator match
      case Some(m) =>
        val c = parent.copy(indent = m, chomp = chomp)
        if folded then lFoldedContent(c) else lLiteralContent(c)
      case None =>
        detectedIndent(parent).flatMapX:
          case Some(m) =>
            val c = parent.copy(indent = m, chomp = chomp)
            if folded then lFoldedContent(c) else lLiteralContent(c)
          case None =>
            lChompedEmpty(parent.copy(chomp = chomp)).map(empty =>
              ScalarNode(empty, if folded then ScalarStyle.Folded else ScalarStyle.Literal)
            )

  // 8.2. Block Collection Styles
  /** §8.2.1: `l+block-sequence(n)` - a block sequence node. */
  def lBlockSequenceBody(c: Ctx)(using Session)(using P[Any]): P[Node] =
    clBlockSeqEntry(c).flatMapX: first =>
      (sLCommentsC ~ startOfLine ~ sIndent(c) ~ clBlockSeqEntry(c)).rep.flatMapX: rest =>
        sLCommentsC.map: last =>
          // Single pass: the separator before item k+1 carries item k's inline comment and item k+1's
          // leading comments, so one pending item is finalized per separator.
          val items = Vector.newBuilder[Node]
          var pending = first
          rest.foreach: (sep, item) =>
            items += inlineComment(pending, sep.inline)
            pending = leadingComments(item, sep.lines)
          items += inlineComment(pending, last.inline)
          trailingComments(SequenceNode(items.result(), CollectionStyle.Block), last.lines)

  /** §8.2.2: `l+block-mapping(n)` - a block mapping node. */
  def lBlockMappingBody(c: Ctx)(using Session)(using P[Any]): P[Node] =
    nslBlockMapEntry(c).flatMapX: first =>
      (sLCommentsC ~ startOfLine ~ sIndent(c) ~ nslBlockMapEntry(c)).rep.flatMapX: rest =>
        sLCommentsC.map: last =>
          // Single pass, as in lBlockSequenceBody: leading goes to the key, inline to the value.
          val entries = Vector.newBuilder[(Node, Node)]
          var pendingKey = first._1
          var pendingValue = first._2
          rest.foreach: (sep, entry) =>
            entries += ((pendingKey, inlineComment(pendingValue, sep.inline)))
            pendingKey = leadingComments(entry._1, sep.lines)
            pendingValue = entry._2
          entries += ((pendingKey, inlineComment(pendingValue, last.inline)))
          trailingComments(MappingNode(entries.result(), CollectionStyle.Block), last.lines)

  /** §8.2: a block collection starting at `column` (sequence or mapping). */
  def lBlockCollectionAt(c: Ctx, column: Int)(using Session)(using P[Any]): P[Node] =
    marked(P(lBlockSequenceBody(c.copy(indent = column)) | lBlockMappingBody(c.copy(indent = column))))

  /** A node, possibly prefixed by tag/anchor properties.
    *
    * §8.2 / §9.1: `s-l+block-node(n,c)` with properties - tries block scalar, block collection, properties, alias and
    * flow content. Dispatched on the first character where the alternatives are disjoint, so a plain scalar (the common
    * case) does not build and fail the block-collection, property and alias parsers first.
    */
  def slNodeAt(
      entry: Ctx,
      column: Int,
      flowIndent: Int,
      allowIndentlessSequence: Boolean,
      allowBlockCollection: Boolean
  )(using Session)(using P[Any]): P[Node] =
    marked:
      val ch = peekChar
      if ch == '|' || ch == '>' then slBlockScalar(entry)
      else
        // A block collection can only start with `-` (sequence), `?`/`:` (explicit or empty key), a flow or
        // quoted start (collection or scalar used as key), properties, or a plain scalar that still has a `:`
        // indicator ahead on the line (the key must end on the line it starts on).
        def blockCollection: P[Node] =
          if !allowBlockCollection then Fail
          else if ch == '-' || ch == '?' || ch == ':' || ch == '[' || ch == '{' || ch == '"' || ch == '\'' ||
            ch == '&' || ch == '!'
          then lBlockCollectionAt(entry, column)
          else if mappingValueAhead then lBlockCollectionAt(entry, column)
          else Fail
        def properties: P[Node] =
          if ch != '&' && ch != '!' then Fail
          else
            cnsProperties(entry.copy(indent = column)).flatMapX { props =>
              P(
                sWhiteRun().flatMapX { _ =>
                  P(slBlockScalar(entry) | nsFlowContent(entry.copy(indent = flowIndent, style = Style.FlowOut)))
                    .map(node => attachProperties(Some(props), node))
                } |
                  (sbCommentC ~ lCommentC.rep ~ slNextLineNode(
                    entry,
                    flowIndent,
                    requireDeeper = true,
                    allowIndentlessSequence,
                    propertyGuard = (props._1.isDefined, props._2.isDefined)
                  ))
                    .map { case (inline, lines, node) =>
                      attachProperties(
                        Some(props),
                        inlineComment(leadingComments(node, lines.flatten.toVector), inline)
                      )
                    } |
                  eScalar.map(node => attachProperties(Some(props), node))
              )
            }
        P(
          (if ch == '&' || ch == '!' then slBlockScalar(entry) else Fail) |
            blockCollection |
            properties |
            (if ch == '*' then cnsAliasNode else Fail) |
            nsFlowContent(entry.copy(indent = flowIndent, style = Style.FlowOut))
        )

  /** §8.2.1: `c-l-block-seq-entry(n)` - `-` followed by a node or empty. */
  def clBlockSeqEntry(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P(
      "-" ~ !nsChar ~ (
        sWhiteRun().flatMapX { case (length, hasTab) =>
          slNodeAt(
            c,
            c.indent + 1 + length,
            c.indent + 1,
            allowIndentlessSequence = false,
            allowBlockCollection = !hasTab
          )
        } |
          (sbCommentC ~ lCommentC.rep ~ slNextLineNode(
            c,
            c.indent + 1,
            requireDeeper = true,
            allowIndentlessSequence = false
          )).map { case (inline, lines, node) =>
            inlineComment(leadingComments(node, lines.flatten.toVector), inline)
          } |
          (eNode ~ sLCommentsC).map { case (node, sep) => trailingComments(inlineComment(node, sep.inline), sep.lines) }
      )
    )

  /** Node starting on a following line.
    *
    * §8.2: a node starting on the following line at a given indentation.
    */
  def slNextLineNode(
      entry: Ctx,
      flowIndent: Int,
      requireDeeper: Boolean,
      allowIndentlessSequence: Boolean,
      propertyGuard: (Boolean, Boolean) = (false, false)
  )(using Session)(using ctx: P[Any]): P[Node] =
    // Scans the spaces of the next line in one pass (the grammar is `s-space*` followed by white), instead of one
    // parser call per space: a nested document re-scans its indentation at every level.
    val input = ctx.input
    val start = ctx.index
    var i = start
    while input.isReachable(i) && input(i) == ' ' do i += 1
    val column = i - start
    var j = i
    while input.isReachable(j) && (input(j) == ' ' || input(j) == '\t') do j += 1
    if column < entry.indent then Fail
    else if column == entry.indent then
      if allowIndentlessSequence then
        ctx.freshSuccessUnit(i).flatMapX(_ => lBlockSequenceBody(entry.copy(indent = column)))
      else Fail
    else
      ctx
        .freshSuccessUnit(j)
        .flatMapX: _ =>
          P(
            lBlockCollectionAt(entry, column) |
              ((if propertyGuard._1 then !"!" else Pass) ~ (if propertyGuard._2 then !"&" else Pass) ~
                slNodeAt(entry, column, flowIndent, allowIndentlessSequence, allowBlockCollection = true))
          )

  /** §8.1.1: a block scalar with optional properties. */
  def slBlockScalar(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P((cnsProperties(c) ~ sWhite.rep(1)).? ~ (clLiteral(c) | clFolded(c))).map:
      case (props, scalar) =>
        attachProperties(props, scalar)

  // 8.2.1. Block Sequences / 8.2.2. Block Mappings
  /** §8.2.2: `ns-l-block-map-entry(n)` - explicit or implicit entry. */
  def nslBlockMapEntry(c: Ctx)(using Session)(using P[Any]): P[(Node, Node)] =
    P(clBlockMapExplicitEntry(c) | nslBlockMapImplicitEntry(c))

  /** True when a mapping value indicator (`:`) may still appear on the current line.
    *
    * An implicit entry can only succeed if a `:` indicator follows its key, and the key ends on the line it starts on:
    * scalars in key context are single-line (§7.3) and `s-separate-in-line` cannot cross a line break. Flow collections -
    * possibly behind tag/anchor properties - are the exception, as they may span lines. When no `:` can appear, the
    * entry is skipped instead of parsing the same text twice: once as a candidate key, then as the value.
    */
  private def mappingValueAhead(using ctx: P[Any]): Boolean =
    val input = ctx.input
    var i = ctx.index
    while input.isReachable(i) && (input(i) == ' ' || input(i) == '\t') do i += 1
    if input.isReachable(i) && "[{&!".contains(input(i)) then true
    else
      var found = false
      i = ctx.index
      var go = true
      while go && input.isReachable(i) do
        val ch = input(i)
        if ch == '\n' || ch == '\r' then go = false
        else if ch == ':' && (!input.isReachable(i + 1) || " \t\n\r".contains(input(i + 1))) then
          found = true
          go = false
        else i += 1
      found

  /** §8.2.2: `ns-l-block-map-implicit-entry(n)`. */
  def nslBlockMapImplicitEntry(c: Ctx)(using Session)(using P[Any]): P[(Node, Node)] =
    if !mappingValueAhead then Fail
    else
      Index.flatMapX: start =>
        nssBlockMapImplicitKey(c).flatMapX { key =>
          (checkImplicitKey(start) ~ clBlockMapImplicitValue(c)).map(value => (key, value))
        } | (eNode ~ clBlockMapImplicitValue(c))

  /** §8.2.2: `ns-s-block-map-implicit-key(c)` - key limited to one line. */
  def nssBlockMapImplicitKey(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P(nsFlowNode(c.copy(style = Style.BlockKey)) ~ sWhite.rep)

  /** §8.2.2: `c-l-block-map-implicit-value(n)` - `:` followed by the value. */
  def clBlockMapImplicitValue(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P(
      ":" ~ &(sWhite | bChar | End) ~ (
        sWhiteRun().flatMapX { case (length, _) =>
          slNodeAt(c, c.indent + 1 + length, c.indent + 1, allowIndentlessSequence = true, allowBlockCollection = false)
        } |
          (sbCommentC ~ lCommentC.rep ~ slNextLineNode(
            c,
            c.indent + 1,
            requireDeeper = true,
            allowIndentlessSequence = true
          )).map { case (inline, lines, node) =>
            inlineComment(leadingComments(node, lines.flatten.toVector), inline)
          } |
          (eNode ~ sLCommentsC).map { case (node, sep) => trailingComments(inlineComment(node, sep.inline), sep.lines) }
      )
    )

  /** §8.2.2: `c-l-block-map-explicit-entry(n)` - `?` key and `:` value. */
  def clBlockMapExplicitEntry(c: Ctx)(using Session)(using P[Any]): P[(Node, Node)] =
    clBlockMapExplicitKey(c).flatMapX: key =>
      lBlockMapExplicitValue(c).map(v => (key, v)) | Pass((key, ScalarNode("")))

  /** §8.2.2: `c-l-block-map-explicit-key(n)`. */
  def clBlockMapExplicitKey(c: Ctx)(using Session)(using P[Any]): P[Node] =
    P(
      "?" ~ &(sWhite | bChar | End) ~/ (
        sWhiteRun().flatMapX { case (length, hasTab) =>
          if hasTab then Fail
          else
            slNodeAt(
              c,
              c.indent + 1 + length,
              c.indent + 1,
              allowIndentlessSequence = true,
              allowBlockCollection = true
            )
        } |
          (sbCommentC ~ lCommentC.rep ~ slNextLineNode(
            c,
            c.indent + 1,
            requireDeeper = false,
            allowIndentlessSequence = true
          )).map { case (inline, lines, node) =>
            inlineComment(leadingComments(node, lines.flatten.toVector), inline)
          } |
          eNode
      )
    )

  /** §8.2.2: `l-block-map-explicit-value(n)`. */
  def lBlockMapExplicitValue(c: Ctx)(using Session)(using P[Any]): P[Node] =
    sLCommentsC.flatMapX: before =>
      P(
        sIndent(c) ~ ":" ~ (
          sWhiteRun().flatMapX { case (length, hasTab) =>
            if hasTab then Fail
            else
              slNodeAt(
                c,
                c.indent + 1 + length,
                c.indent + 1,
                allowIndentlessSequence = false,
                allowBlockCollection = true
              )
          } |
            (sbCommentC ~ lCommentC.rep ~ slNextLineNode(
              c,
              c.indent + 1,
              requireDeeper = false,
              allowIndentlessSequence = true
            )).map { case (inline, lines, node) =>
              inlineComment(leadingComments(node, lines.flatten.toVector), inline)
            } |
            (eNode ~ sLCommentsC).map:
              case (node, sep) =>
                trailingComments(inlineComment(node, sep.inline), sep.lines)
        )
      ).map(node => leadingComments(node, before.lines ++ before.inline.toVector))

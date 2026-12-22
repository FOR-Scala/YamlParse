package cua.li.ti.yaml.parser

import cua.li.ti.yaml.graph.*
import cua.li.ti.yaml.model.*

import fastparse.*
import fastparse.NoWhitespace.*

/** A stream element: a document, or a `...` suffix attached to the preceding one (§9.1.1).
  */
private[parser] enum StreamItem:
  case Doc(document: Document)
  case Suffix

trait Streams extends BlockStyles:

  // 9.1. Documents
  /** §9.1.1: `l-document-prefix` - optional BOM and comments before a document. */
  def lDocumentPrefix(using Session)(using P[Any]): P[Vector[Comment]] =
    P(cByteOrderMark.? ~ lCommentC.rep).map(_.flatten.toVector)

  /** §9.1.4: `l-document-suffix` - `...` plus an optional comment. */
  def lDocumentSuffix(using P[Any]): P[Unit] = P(cDocumentEnd ~ sbComment)

  /** §6.8: applies a directive to the current document's session state. */
  def applyDirective(d: YamlDirective)(using s: Session): Unit = d match
    case v: YamlDirectiveVersion => s.documentVersion = Some(v)
    case t: YamlDirectiveTag     => s.tagContext.define(t.handle, t.prefix)
    case _                       => ()

  /** §6.8: at most one YAML and one TAG directive per handle and document; major versions other than 1 are rejected.
    *
    * §6.8: at most one YAML and one TAG directive per handle and document; major versions other than 1 are rejected.
    */
  private def checkDirective(d: YamlDirective)(using Session): Boolean = d match
    case YamlDirectiveVersion(v) =>
      val major = v.takeWhile(_ != '.').toIntOption.getOrElse(-1)
      major == 1 && summon[Session].documentVersion.isEmpty
    case YamlDirectiveTag(handle, _) =>
      !summon[Session].tagDirectives.contains(handle)
    case _ => true

  /** §6.8: one directive line, validated against the current session. */
  def lDirectiveLine(c: Ctx)(using Session)(using P[Any]): P[Unit] =
    lDirective(c).flatMapX: d =>
      if checkDirective(d) then
        Pass(()).map: _ =>
          d match
            case t: YamlDirectiveTag => summon[Session].tagDirectives += t.handle
            case _                   => ()
          applyDirective(d)
      else Fail

  /** Content of a document. `column` is the current column (0 at line start, 3 right after a `---` marker).
    *
    * §9.1.2/§9.1.3: document content; `column` is the current column (0 at line start, 3 right after a `---` marker).
    */
  def lDocumentContent(c: Ctx, column: Int)(using Session)(using P[Any]): P[Node] =
    P(
      sWhiteRun(min = 0).flatMapX { case (length, _) =>
        slNodeAt(
          c,
          column + length,
          flowIndent = c.indent + 1,
          allowIndentlessSequence = false,
          allowBlockCollection = column == 0
        )
      } |
        (sbCommentC ~ lCommentC.rep ~ !cForbidden ~ slNextLineNode(
          c,
          flowIndent = c.indent + 1,
          requireDeeper = false,
          allowIndentlessSequence = false
        )).map:
          case (inline, lines, node) =>
            inlineComment(leadingComments(node, lines.flatten.toVector), inline)
    ).flatMapX: node =>
      sLCommentsC.map { trailing => trailingComments(inlineComment(node, trailing.inline), trailing.lines) }

  /** §9.1.2: `l-bare-document` - content without a `---` marker. */
  def lBareDocument(c: Ctx)(using Session)(using P[Any]): P[Document] =
    P(!cForbidden ~ lDocumentContent(c, 0)).map(Document(_))

  /** §9.1.3: `l-explicit-document` - `---` plus optional content. */
  def lExplicitDocument(c: Ctx)(using Session)(using P[Any]): P[Document] =
    P(cDirectivesEnd ~ (lDocumentContent(c, 3) | (eNode ~ sLComments))).map(Document(_, explicitStart = true))

  /** §9.1.3: directions followed by an explicit document. */
  def lDirectiveDocument(c: Ctx)(using Session)(using P[Any]): P[Document] =
    P(lDirectiveLine(c).rep(1) ~ lExplicitDocument(c)).map(_.copy(hasDirectives = true))

  /** §9.1: a document body after resetting per-document directive state. */
  def lDocumentBody(c: Ctx)(using Session)(using P[Any]): P[Document] =
    P(
      Pass(())
        .map(_ => summon[Session].resetDocument()) ~ (lDirectiveDocument(c) | lExplicitDocument(c) | lBareDocument(c))
    )

  // 9.2. Streams
  /** §9.1.1: `l-any-document` with its optional document suffix. */
  def lStreamItem(c: Ctx)(using Session)(using P[Any]): P[StreamItem] =
    lDocumentPrefix.flatMapX: leading =>
      (
        lDocumentBody(c).flatMapX { doc =>
          (lDocumentSuffix ~ Pass(1)).rep.map: suffixes =>
            val document = if suffixes.nonEmpty then doc.copy(explicitEnd = true) else doc
            StreamItem.Doc(
              if summon[Session].preserveComments then
                document.copy(leadingComments = leading ++ document.leadingComments)
              else document
            )
        } | lDocumentSuffix.map(_ => StreamItem.Suffix)
      )

  /** Folds the stream items into documents, attaching `...` suffixes to the preceding document (§9.1.4).
    */
  private def streamDocuments(items: Seq[StreamItem]): Vector[Document] =
    items.foldLeft(Vector.empty[Document]):
      case (acc, StreamItem.Suffix) => acc.lastOption.map(d => acc.init :+ d.copy(explicitEnd = true)).getOrElse(acc)
      case (acc, StreamItem.Doc(d)) => acc :+ d

  /** §9.2: enforces that documents are separated by `---` or `...`. */
  private def validStreamItems(items: Seq[StreamItem]): Boolean =
    var previous: Option[Document] = None
    var suffixSincePrevious = false
    var valid = true
    items.foreach:
      case StreamItem.Suffix => suffixSincePrevious = true
      case StreamItem.Doc(d) =>
        previous.foreach: prev =>
          if !prev.explicitEnd && !suffixSincePrevious && !d.explicitStart then valid = false
          if d.hasDirectives && !prev.explicitEnd && !suffixSincePrevious then valid = false
        previous = Some(d)
        suffixSincePrevious = d.explicitEnd
    valid

  /** §9.2: `l-yaml-stream` - the whole stream (the parser entry point). */
  def lYamlStream(c: Ctx)(using Session)(using P[Any]): P[Vector[Document]] =
    lDocumentPrefix.flatMapX: first =>
      lStreamItem(c).rep.flatMapX: items =>
        if !validStreamItems(items) then Fail
        else
          lDocumentPrefix.flatMapX: last =>
            P(sWhite.rep ~ End).map: _ =>
              val docs = streamDocuments(items)
              if !summon[Session].preserveComments then docs
              else
                val withFirst = docs.headOption match
                  case Some(d) => d.copy(leadingComments = first ++ d.leadingComments) +: docs.tail
                  case None    => docs
                withFirst.lastOption match
                  case Some(d) => withFirst.init :+ d.copy(trailingComments = d.trailingComments ++ last)
                  case None    => withFirst

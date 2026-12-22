package cua.li.ti.yaml.parser

import cua.li.ti.yaml.graph.*

import fastparse.*
import fastparse.NoWhitespace.*

/** The pre-scanner double-quoted content rule, kept as a differential oracle for [[FlowStyles.nbDoubleMultiLine]].
  */
class LegacyDoubleQuoted extends Streams:

  enum LegacyChunk:
    case Raw(s: String)
    case Escaped(s: String)
    def text: String = this match
      case Raw(s)     => s
      case Escaped(s) => s
    def isRawSpace: Boolean = this match
      case Raw(s) => s.forall(ch => ch == ' ' || ch == '\t')
      case _      => false

  def nbDoubleLineLegacyChunks(c: Ctx)(using P[Any]): P[Seq[LegacyChunk]] =
    P(
      (sDoubleEscaped(c).map(LegacyChunk.Escaped.apply) |
        nsEscCharValue.map(LegacyChunk.Escaped.apply) |
        sWhite.!.map(LegacyChunk.Raw.apply) |
        (!CharIn("\\\\\"") ~ nbJson).!.map(LegacyChunk.Raw.apply)).rep
    )

  private def renderLegacyChunks(first: Seq[LegacyChunk], rest: Seq[(String, Seq[LegacyChunk])]): String =
    val sb = new StringBuilder
    def append(chunks: Seq[LegacyChunk], followedByFold: Boolean): Unit =
      val kept =
        if followedByFold then chunks.reverse.dropWhile(_.isRawSpace).reverse
        else chunks
      kept.foreach(chunk => sb.append(chunk.text))
    append(first, rest.nonEmpty)
    rest.zipWithIndex.foreach:
      case ((fold, chunks), i) =>
        sb.append(fold)
        append(chunks, followedByFold = i < rest.length - 1)
    sb.toString

  override def nbDoubleMultiLine(c: Ctx)(using P[Any]): P[String] =
    P(nbDoubleLineLegacyChunks(c) ~ (foldedBreak(c) ~ nbDoubleLineLegacyChunks(c)).rep).map:
      case (first, rest) =>
        renderLegacyChunks(first, rest)

/** The pre-scanner single-quoted content rules, kept as a differential oracle for [[FlowStyles.nbSingleMultiLine]].
  */
class LegacySingleQuoted extends Streams:
  override def cQuotedQuote(using P[Any]): P[String] = P("''").map(_ => "'")

  override def nbSingleLineContent(using P[Any]): P[String] =
    P((cQuotedQuote | (!CharIn("'") ~ nbJson).!).rep).map(_.mkString)

  override def nbSingleMultiLine(c: Ctx)(using P[Any]): P[String] =
    P(nbSingleLineContent ~ (foldedBreak(c) ~ nbSingleLineContent).rep).map:
      case (first, rest) =>
        rest.foldLeft(first):
          case (acc, (fold, next)) =>
            trimEnd(acc) + fold + next.dropWhile(_ == ' ')

  private def trimEnd(s: String): String = s.reverse.dropWhile(ch => ch == ' ' || ch == '\t').reverse

/** The pre-scanner rules for the remaining leaf scanners, as an oracle. */
class LegacyLeafScanners extends Streams:
  override def nbDoubleOneLine(using P[Any]): P[String] =
    P((nsEscCharValue | (!CharIn("\\\\\"") ~ nbJson).!).rep).map(_.mkString)

  override def nsPlainNextLine(c: Ctx)(using P[Any]): P[String] =
    P(foldedBreak(c) ~ (nsPlainWord(c) ~ (sWhite.rep ~ nsPlainWord(c)).rep).!).map:
      case (fold, content) =>
        fold + content

/** The pre-unification flow sequence entry, kept as a differential oracle. */
class LegacyFlowSequenceEntry extends Streams:
  override def nsFlowSeqEntry(c: Ctx)(using Session)(using P[Any]): P[Node] = P(nsFlowPair(c) | nsFlowNode(c))

/** Differential oracles for the hand-written scanners and the unified flow entry.
  *
  * Each test keeps the old combinator rule as an oracle and compares success/failure and the produced value over
  * boundary-character corpora (fixed cases, exhaustive short combinations, seeded random strings).
  */
class DifferentialSuite extends munit.FunSuite:

  test("double-quoted scanner agrees with the combinator rule on boundary characters"):
    val legacy = new LegacyDoubleQuoted
    def outcome(run: (Ctx, P[Any]) => P[String], input: String): Option[String] =
      given Session = Session()
      fastparse.parse(input, p => run(Ctx.initial, p)) match
        case Parsed.Success(value, _) => Some(value)
        case _: Parsed.Failure        => None
    def legacyOutcome(input: String): Option[String] =
      outcome((c, p) => legacy.nbDoubleMultiLine(c)(using p), input)
    def scannedOutcome(input: String): Option[String] =
      outcome((c, p) => YamlParser.nbDoubleMultiLine(c)(using p), input)
    def wrapped(content: String): String = "\"" + content + "\""
    val fixed = Seq(
      "a b",
      "a\n b",
      "a\n\n b",
      "a  \n b",
      "a \\\n b",
      "a\\\n b",
      "a\\n b",
      "a\\tb",
      "a\\ b",
      "a\\\\ b",
      "a\\\" b",
      "\\x41",
      "\\u00e9",
      "\\U0001F601",
      "a \t \n b",
      "é",
      "\uD83D\uDE01",
      "a\\\n\n b",
      "\\",
      "a\r\n b",
      "a\r b",
      "\ttab\ttab",
      "a#b",
      "a #b",
      "a\u0085b",
      "a\u2028b"
    )
    val alphabet = Vector('a', ' ', 'b', '\\', '\n', '\t', '"', '\'', 'é')
    val exhaustive = for
      x <- alphabet
      y <- alphabet
      z <- alphabet
    yield s"$x$y$z"
    val random = new scala.util.Random(20261217L)
    val generated = (0 until 300).map: _ =>
      val length = 4 + random.nextInt(5)
      (0 until length).map(_ => alphabet(random.nextInt(alphabet.length))).mkString
    (fixed ++ exhaustive ++ generated).foreach: content =>
      val input = wrapped(content)
      assertEquals(scannedOutcome(input), legacyOutcome(input), s"input: $input")

  test("single-quoted scanner agrees with the combinator rule"):
    val legacy = new LegacySingleQuoted
    def outcome(run: (Ctx, P[Any]) => P[String], input: String): Option[String] =
      given Session = Session()
      fastparse.parse(input, p => run(Ctx.initial, p)) match
        case Parsed.Success(value, _) => Some(value)
        case _: Parsed.Failure        => None
    val fixed = Seq(
      "a b",
      "a\n b",
      "a\n\n b",
      "a  \n b",
      "a \n b",
      "it''s",
      "a''\n b",
      "é",
      "a\t\n b",
      "a\\nb",
      "\n a",
      "a\n",
      "''",
      "'''",
      "a\n\n\n b"
    )
    val alphabet = Vector('a', ' ', 'b', '\'', '\n', '\t', 'é', '\\', '"')
    val exhaustive = for x <- alphabet; y <- alphabet; z <- alphabet yield s"$x$y$z"
    val random = new scala.util.Random(20261217L)
    val generated = (0 until 300).map: _ =>
      val length = 4 + random.nextInt(5)
      (0 until length).map(_ => alphabet(random.nextInt(alphabet.length))).mkString
    (fixed ++ exhaustive ++ generated).foreach: content =>
      val input = "'" + content + "'"
      val legacyValue = outcome((c, p) => legacy.nbSingleMultiLine(c)(using p), input)
      val scannedValue = outcome((c, p) => YamlParser.nbSingleMultiLine(c)(using p), input)
      assertEquals(scannedValue, legacyValue, s"input: $input")

  test("nbDoubleOneLine agrees with the combinator rule"):
    val legacy = new LegacyLeafScanners
    def outcome(run: (Ctx, P[Any]) => P[Any], input: String): Option[Any] =
      val session = Session()
      fastparse.parse(input, p => run(Ctx.initial, p)) match
        case Parsed.Success(value, _) => Some(value)
        case _: Parsed.Failure        => None
    val fixed = Seq(
      "a b",
      "a\\n b",
      "a\\tb",
      "a\\ b",
      "a\\\\ b",
      "a\\\" b",
      "\\x41",
      "\\u00e9",
      "é",
      "\uD83D\uDE01",
      "a\\ b\\ c",
      "a#b",
      "a\\",
      "\\",
      "a\\q"
    )
    val alphabet = Vector('a', ' ', '\\', '"', '\n', '\t', '#', 'é')
    val exhaustive = for x <- alphabet; y <- alphabet; z <- alphabet yield s"$x$y$z"
    (fixed ++ exhaustive).foreach: content =>
      val legacyValue = outcome((c, p) => legacy.nbDoubleOneLine(using p), content)
      val scannedValue = outcome((c, p) => YamlParser.nbDoubleOneLine(using p), content)
      assertEquals(scannedValue, legacyValue, s"input: $content")

  test("nsPlainNextLine agrees with the combinator rule"):
    val legacy = new LegacyLeafScanners
    val fixed = Seq(
      "\n b",
      "\n  b c",
      " \n b",
      "\n b: c",
      "\n b #c",
      "\n b, c",
      "\n 'q'",
      "\n\n b",
      "\n b  c",
      "\n b\tc",
      "\n -b",
      "\n b-c"
    )
    val alphabet = Vector(' ', 'a', 'b', ':', '#', ',', '\t', '\n', '-')
    val exhaustive = for x <- alphabet; y <- alphabet; z <- alphabet yield s"\n$x$y$z"
    val styles = Seq(Style.BlockIn, Style.FlowIn)
    styles.foreach: style =>
      (fixed ++ exhaustive).foreach: content =>
        def runWith(run: (Ctx, P[Any]) => P[Any]): Option[Any] =
          val session = Session()
          fastparse.parse(content, p => run(Ctx.initial.copy(style = style), p)) match
            case Parsed.Success(value, _) => Some(value)
            case _: Parsed.Failure        => None
        val legacyValue = runWith((c, p) => legacy.nsPlainNextLine(c)(using p))
        val scannedValue = runWith((c, p) => YamlParser.nsPlainNextLine(c)(using p))
        assertEquals(scannedValue, legacyValue, s"style: $style input: ${content.replace("\n", "\\n")}")

  test("unified entry agrees with pair-or-node on flow sequences"):
    val legacy = new LegacyFlowSequenceEntry
    def outcome(run: (Ctx, Session, P[Any]) => P[Node], input: String): Option[Node] =
      val session = Session()
      fastparse.parse(input, p => run(Ctx.initial, session, p)) match
        case Parsed.Success(value, _) => Some(Node.stripMarks(value))
        case _: Parsed.Failure        => None
    val fixed = Seq(
      "[a]",
      "[a, b]",
      "[a: b]",
      "[a: b, c]",
      "[a]",
      "[a :b]",
      "[a: ]",
      "[: b]",
      "[[a]]",
      "[[a]: b]",
      "[{a: b}: c]",
      "['a': b]",
      "[\"a\": b]",
      "[&x a, *x]",
      "[a,]",
      "[,]",
      "[? a: b]",
      "[a\n, b]",
      "[a: [b]]",
      "[a: {b: c}]",
      "[&a [x]: y]",
      "[a, b: c, [d], {e: f}]"
    )
    val tokens = Vector("a", "b c", "'q'", "\"d\"", "[x]", "{k: v}", ":", ",", " ", "&a ", "*a", "&a", "? ", "\n  ")
    val random = new scala.util.Random(20261217L)
    val generated = (0 until 300).map: _ =>
      val length = 1 + random.nextInt(6)
      (0 until length).map(_ => tokens(random.nextInt(tokens.length))).mkString
    (fixed ++ generated).foreach: content =>
      val input = "[" + content + "]"
      assertEquals(
        outcome((c, s, p) => YamlParser.cFlowSequence(c)(using s)(using p), input),
        outcome((c, s, p) => legacy.cFlowSequence(c)(using s)(using p), input),
        s"input: $input"
      )

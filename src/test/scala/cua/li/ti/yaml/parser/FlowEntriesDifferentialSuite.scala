package cua.li.ti.yaml.parser

import cua.li.ti.yaml.graph.*

import fastparse.*
import fastparse.NoWhitespace.*

/** The pre-unification flow sequence entry, kept as a differential oracle. */
class LegacyFlowSequenceEntry extends Streams:
  override def nsFlowSeqEntry(c: Ctx)(using Session)(using P[Any]): P[Node] = P(nsFlowPair(c) | nsFlowNode(c))

/** Differential test: the unified flow sequence entry (node parsed once, then an optional pair value) must agree with
  * the old `pair | node` form on success/failure and on the produced representation.
  */
class FlowSequenceEntryDifferentialSuite extends munit.FunSuite:

  private val legacy = new LegacyFlowSequenceEntry

  private def outcome(run: (Ctx, Session, P[Any]) => P[Node], input: String): Option[Node] =
    val session = Session()
    fastparse.parse(input, p => run(Ctx.initial, session, p)) match
      case Parsed.Success(value, _) => Some(value)
      case _: Parsed.Failure        => None

  test("unified entry agrees with pair-or-node on flow sequences"):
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

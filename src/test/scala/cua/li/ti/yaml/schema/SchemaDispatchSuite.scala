package cua.li.ti.yaml.schema

import cua.li.ti.yaml.schema.YamlSchema.*

import java.util.regex.Pattern

/** Oracle tests for the scalar-resolution dispatch: the exact-string sets must be exactly the languages of the §10.3
  * regexes, the hand-written numeric classifier must agree with the spec regexes, and the numeric-start guard must
  * never hide a string they would match.
  */
class SchemaDispatchSuite extends munit.FunSuite:

  /** The §10.2/§10.3 spec regexes, kept only as an oracle. */
  private object Oracle:
    val JsonInt: Pattern = Pattern.compile("-?(?:0|[1-9][0-9]*)")
    val JsonFloat: Pattern = Pattern.compile("-?(?:0|[1-9][0-9]*)(?:\\.[0-9]*)?(?:[eE][-+]?[0-9]+)?")
    val CoreNull: Pattern = Pattern.compile("null|Null|NULL|~|")
    val CoreBool: Pattern = Pattern.compile("true|True|TRUE|false|False|FALSE")
    val CoreInt: Pattern = Pattern.compile("[-+]?[0-9]+|0o[0-7]+|0x[0-9a-fA-F]+")
    val CoreFloat: Pattern =
      Pattern.compile(
        "[-+]?(?:\\.[0-9]+|[0-9]+(?:\\.[0-9]*)?)(?:[eE][-+]?[0-9]+)?|[-+]?(?:\\.inf|\\.Inf|\\.INF)|(?:\\.nan|\\.NaN|\\.NAN)"
      )
    val IntDecimal: Pattern = Pattern.compile("[-+]?[0-9]+")
    val IntOctal: Pattern = Pattern.compile("0o[0-7]+")
    val IntHex: Pattern = Pattern.compile("0x[0-9a-fA-F]+")

    def matches(pattern: Pattern, value: String): Boolean = pattern.matcher(value).matches()

  private val alphabet = "nNuUlL~tTrRfFaAsSeE0123456789-+._xXoO :#abcZ"

  private lazy val corpus: Seq[String] =
    val fixed = Seq(
      "",
      "~",
      "null",
      "Null",
      "NULL",
      "nul",
      "true",
      "True",
      "TRUE",
      "false",
      "False",
      "FALSE",
      "tru",
      "0",
      "0o7",
      "0x1F",
      "-1",
      "+1.5",
      ".inf",
      ".nan",
      "1e5",
      "a",
      "yes",
      "no",
      "on",
      "off",
      "12:34",
      "1.",
      ".5",
      "1.e5",
      "-0",
      "007",
      "1e",
      "1e+",
      "0x",
      "0o",
      "+0o7",
      "-.inf",
      "-.nan",
      "1E5",
      "10_0"
    )
    val exhaustive = for a <- alphabet; b <- alphabet; c <- alphabet yield s"$a$b$c"
    fixed ++ exhaustive

  /** Longer numeric-ish strings, seeded for reproducibility. */
  private lazy val randomCorpus: Seq[String] =
    val rnd = new scala.util.Random(42)
    val chars = "0123456789+-.eExXoO "
    (1 to 5000).map: _ =>
      val n = 1 + rnd.nextInt(8)
      (0 until n).map(_ => chars(rnd.nextInt(chars.length))).mkString

  test("null/bool exact sets are exactly the regex languages"):
    corpus.foreach: v =>
      assertEquals(CoreNullStrings.contains(v), Oracle.matches(Oracle.CoreNull, v), s"null: '$v'")
      val bool = CoreTrueStrings.contains(v) || CoreFalseStrings.contains(v)
      assertEquals(bool, Oracle.matches(Oracle.CoreBool, v), s"bool: '$v'")
      assertEquals(JsonNullStrings.contains(v), v == "null", s"json null: '$v'")
      assertEquals(JsonTrueStrings.contains(v), v == "true", s"json true: '$v'")
      assertEquals(JsonFalseStrings.contains(v), v == "false", s"json false: '$v'")

  test("numeric classifier agrees with the spec regexes"):
    (corpus ++ randomCorpus).foreach: v =>
      assertEquals(Numbers.coreInt(v), Oracle.matches(Oracle.CoreInt, v), s"core int: '$v'")
      assertEquals(Numbers.coreFloat(v), Oracle.matches(Oracle.CoreFloat, v), s"core float: '$v'")
      assertEquals(Numbers.jsonInt(v), Oracle.matches(Oracle.JsonInt, v), s"json int: '$v'")
      assertEquals(Numbers.jsonFloat(v), Oracle.matches(Oracle.JsonFloat, v), s"json float: '$v'")
      assertEquals(Numbers.decimalInt(v), Oracle.matches(Oracle.IntDecimal, v), s"int decimal: '$v'")
      assertEquals(Numbers.octalInt(v), Oracle.matches(Oracle.IntOctal, v), s"int octal: '$v'")
      assertEquals(Numbers.hexInt(v), Oracle.matches(Oracle.IntHex, v), s"int hex: '$v'")

  test("number regexes only match strings that start like numbers"):
    corpus.foreach: v =>
      val numeric = Oracle.matches(Oracle.CoreInt, v) ||
        Oracle.matches(Oracle.CoreFloat, v) ||
        Oracle.matches(Oracle.JsonInt, v) ||
        Oracle.matches(Oracle.JsonFloat, v)
      if numeric then assert(YamlSchema.startsNumber(v), s"numeric match without numeric start: '$v'")

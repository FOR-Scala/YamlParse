package cua.li.ti.yaml.parser

import cua.li.ti.yaml.model.*

class JsonFastSuite extends munit.FunSuite:

  private val jsonSamples = Seq(
    """{"a": 1, "b": [true, false, null, 2.5, -3e2], "c": {"d": "e\nf"}}""",
    """[1, 2, 3]""",
    """{}""",
    """[]""",
    """{"nested": [[], {}, [{"k": "v"}]]}"""
  )

  test("strict JSON documents take the fast path"):
    jsonSamples.foreach: sample =>
      assert(JsonFastParser.parse(sample).isDefined, sample)
      assertEquals(YamlParser.parseFast(sample), YamlParser.parse(sample), sample)

  test("YAML-only syntax falls back to the full parser"):
    val yamlOnly = Seq(
      "a: 1\n",
      "---\na: 1\n",
      "{a: 1}",
      "{\"a\": 1,}",
      "# comment\n{}",
      "{\"a\": 1 # comment\n}",
      "[\n\t1\n]",
      "'single'",
      "&anchor {a: 1}",
      "{\"a\": |\n  x\n}"
    )
    yamlOnly.foreach: sample =>
      assertEquals(JsonFastParser.parse(sample), None, sample)
      assertEquals(YamlParser.parseFast(sample), YamlParser.parse(sample), sample)

  test("JSON scalars stay typed"):
    assertEquals(
      JsonFastParser.parse("""[1, 1.5, "x", true, null]""").get.head,
      YamlSeq(Seq(YamlInt(1), YamlFloat(Right(BigDecimal("1.5"))), YamlStr("x"), YamlBool(true), YamlNull())): YamlNode
    )

  test("string escapes are decoded"):
    assertEquals(
      JsonFastParser.parse("[\"a\\tb\\\\c\\\"d\\/e\"]").get.head,
      YamlSeq(Seq(YamlStr("a\tb\\c\"d/e"))): YamlNode
    )
    assertEquals(JsonFastParser.parse("[\"\\u00e9\"]").get.head, YamlSeq(Seq(YamlStr("é"))): YamlNode)

  test("malformed JSON is refused"):
    val invalid =
      Seq("[01]", "[1.]", "[.5]", "[+1]", "[\"\\x\"]", "[\"a]", "[1,]", "{\"a\" 1}", "[tru]", "{\"a\": 1, \"a\": 2}")
    invalid.foreach: sample =>
      assertEquals(JsonFastParser.parse(sample), None, sample)

  test("duplicate keys are left to the full parser"):
    assertEquals(JsonFastParser.parse("""{"a": 1, "a": 2}"""), None)
    assertEquals(YamlParser.parseFast("""{"a": 1, "a": 2}"""), YamlParser.parse("""{"a": 1, "a": 2}"""))

  test("surrogate escapes match the full parser"):
    val samples = Seq(
      "[\"\\ud83d\\ude00\"]", // a paired surrogate: 😀
      "[\"\\ud800\"]", // a lone high surrogate
      "[\"\\udc00\"]", // a lone low surrogate
      "{\"\\ud83d\\ude00\": \"\\ud800\"}"
    )
    samples.foreach: sample =>
      assertEquals(YamlParser.parseFast(sample), YamlParser.parse(sample), sample)

  test("a byte-order mark falls back to the full parser"):
    val sample = "\uFEFF{\"a\": 1}"
    assertEquals(JsonFastParser.parse(sample), None)
    assertEquals(YamlParser.parseFast(sample), YamlParser.parse(sample))

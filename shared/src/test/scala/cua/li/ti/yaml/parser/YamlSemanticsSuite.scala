package cua.li.ti.yaml.parser

import cua.li.ti.yaml.Yaml
import cua.li.ti.yaml.YamlError
import cua.li.ti.yaml.schema.{YamlCoreSchema, YamlFailsafeSchema, YamlJsonSchema}
import cua.li.ti.yaml.model.*

import java.nio.charset.StandardCharsets

class YamlSemanticsSuite extends munit.FunSuite:

  private def parse(input: String): Either[YamlError, Vector[YamlNode]] = YamlParser.parse(input)
  private def one(input: String): YamlNode = parse(input).fold(err => fail(s"$err for $input"), _.head)
  private def parseFails(input: String): String = parse(input) match
    case Left(err) => err.problem
    case Right(v)  => fail(s"expected failure for $input, got $v")

  // ---- Schemas -------------------------------------------------------------

  test("failsafe schema keeps everything as strings"):
    assertEquals(YamlParser.parseWith(new YamlFailsafeSchema)("42"), Right(Vector(YamlStr("42"))))
    assertEquals(YamlParser.parseWith(new YamlFailsafeSchema)("true"), Right(Vector(YamlStr("true"))))
    assertEquals(YamlParser.parseWith(new YamlFailsafeSchema)("null"), Right(Vector(YamlStr("null"))))

  test("core schema resolves plain scalars"):
    assertEquals(one("42"), YamlInt(42): YamlNode)
    assertEquals(one("0o17"), YamlInt(15): YamlNode)
    assertEquals(one("0x1F"), YamlInt(31): YamlNode)
    assertEquals(one("true"), YamlBool(true): YamlNode)
    assertEquals(one("FALSE"), YamlBool(false): YamlNode)
    assertEquals(one("null"), YamlNull(): YamlNode)
    assertEquals(one("~"), YamlNull(): YamlNode)
    assertEquals(one("1.5"), YamlFloat(Right(BigDecimal("1.5"))): YamlNode)
    assertEquals(one(".inf"), YamlFloat(Left(YamlPosInf)): YamlNode)
    assertEquals(one("plain"), YamlStr("plain"): YamlNode)

  test("quoted scalars are always strings"):
    assertEquals(one("\"42\""), YamlStr("42"): YamlNode)
    assertEquals(one("'true'"), YamlStr("true"): YamlNode)

  test("json schema rejects unmatched plain scalars"):
    assertEquals(
      YamlParser.parseWith(new YamlJsonSchema)("foo"),
      Left(YamlError.semantic("plain scalar 'foo' does not match any JSON-schema tag"))
    )
    assertEquals(YamlParser.parseWith(new YamlJsonSchema)("12"), Right(Vector(YamlInt(12))))
    assertEquals(YamlParser.parseWith(new YamlJsonSchema)("\"foo\""), Right(Vector(YamlStr("foo"))))

  test("json schema keeps numeric precision like the core schema"):
    // 1.0e400 overflows Double but is an exact finite BigDecimal
    assertEquals(YamlParser.parseWith(new YamlJsonSchema)("1.0e400"), parse("1.0e400"))
    assertEquals(parse("1.0e400"), Right(Vector(YamlFloat(Right(BigDecimal("1.0e400"))))))

  test("non-specific tag ! disables resolution"):
    assertEquals(one("! 12"), YamlStr("12"): YamlNode)
    assertEquals(one("! [1, 2]"), YamlSeq(Seq(YamlInt(1), YamlInt(2))): YamlNode)

  test("explicit tags construct typed nodes"):
    assertEquals(one("!!int 42"), YamlInt(42): YamlNode)
    assertEquals(one("!!str 42"), YamlStr("42"): YamlNode)
    assertEquals(one("!!bool true"), YamlBool(true): YamlNode)
    assertEquals(one("!!null anything"), YamlNull(): YamlNode)

  test("yaml.org type extensions"):
    assertEquals(one("!!binary SGVsbG8="), YamlBinary("Hello".getBytes(StandardCharsets.UTF_8)): YamlNode)
    assertEquals(
      one("!!timestamp 2001-12-15T02:59:43.1Z"),
      YamlTimestamp(java.time.ZonedDateTime.parse("2001-12-15T02:59:43.1Z")): YamlNode
    )
    assertEquals(one("!!set {a: null, b: null}"), YamlSet(Set(YamlStr("a"), YamlStr("b")): Set[YamlNode]): YamlNode)
    one("!!omap\n- a: 1\n- b: 2\n") match
      case m: YamlMapNode =>
        assertEquals(m.pairs.toSeq, Seq(YamlStr("a") -> (YamlInt(1): YamlNode), YamlStr("b") -> (YamlInt(2): YamlNode)))
      case other => fail(s"expected an ordered map, got $other")

  test("invalid timestamp fields are errors, not exceptions"):
    // the timestamp patterns match, but the fields are out of range
    assert(parse("!!timestamp 2001-13-45").isLeft)
    assert(parse("!!timestamp 2001-12-15T25:59:43.1Z").isLeft)
    assert(parse("!!timestamp 2001-12-15T02:59:43.1+99").isLeft)
    assert(parse("!!timestamp 2001-12-15T02:59:43.1+1:2:3").isLeft)

  // ---- Composition ---------------------------------------------------------

  test("anchors and aliases share the node"):
    val node = one("a: &x {k: v}\nb: *x\n").asInstanceOf[YamlMapNode]
    assert(node.key(YamlStr("a")).contains(node.key(YamlStr("b")).get))

  test("unidentified alias is an error"):
    parseFails("*nope\n")

  test("cyclic alias in a mapping is represented"):
    val node = one("&a {b: *a}")
    node match
      case m: YamlMapNode => assert(m.pairs(YamlStr("b")) eq m)
      case other          => fail(s"expected a map, got $other")

  test("cyclic alias in a sequence is a partial representation"):
    assertEquals(one("&a [*a]"), YamlSeq(Seq(YamlAlias("a"))): YamlNode)

  test("nested cyclic alias in a sequence is a partial representation"):
    assertEquals(one("&a [1, [*a]]"), YamlSeq(Seq(YamlInt(1), YamlSeq(Seq(YamlAlias("a"))))): YamlNode)

  test("duplicate mapping keys are rejected in strict mode"):
    val strict = new YamlCoreSchema:
      override def allowDuplicateKeys: Boolean = false
    assert(YamlParser.parseWith(strict)("a: 1\na: 2\n").left.exists(_.problem.contains("duplicate")))
    assert(
      YamlParser.parseWith(strict)("{1: a, 0x1: b}\n").left.exists(_.problem.contains("duplicate"))
    ) // both resolve to !!int 1
    assert(YamlParser.parseWith(strict)("[1, 2]: x\n").isRight) // different keys are fine
    // default is last-wins, matching the yaml-test-suite
    assertEquals(one("a: 1\na: 2\n").asInstanceOf[YamlMapNode].key(YamlStr("a")), Some(YamlInt(2): YamlNode))

  test("merge keys expand mappings"):
    val node = one("base: &b {x: 1, y: 2}\nderived:\n  <<: *b\n  y: 3\n").asInstanceOf[YamlMapNode]
    val derived = node.key(YamlStr("derived")).get.asInstanceOf[YamlMapNode]
    assertEquals(derived.key(YamlStr("x")), Some(YamlInt(1): YamlNode))
    assertEquals(derived.key(YamlStr("y")), Some(YamlInt(3): YamlNode))

  test("merge keys require mapping values"):
    assert(parseFails("<<: 1\n").contains("merge key requires a mapping"))

  // ---- Directives ----------------------------------------------------------

  test("duplicate %TAG handle is rejected"):
    assert(parseFails("%TAG !e! tag:a:\n%TAG !e! tag:b:\n--- x\n").nonEmpty)

  test("yaml version directives"):
    assert(parse("%YAML 1.1\n--- x\n").isRight)
    assert(parse("%YAML 1.2\n--- x\n").isRight)
    assert(parse("%YAML 2.0\n--- x\n").isLeft)
    assert(parse("%YAML 1.2\n%YAML 1.2\n--- x\n").isLeft)

  test("tag directives apply per document only"):
    assert(parse("%TAG !e! tag:a:\n--- !e!x v\n--- !e!x v\n").isLeft)

  // ---- Limits and encodings ------------------------------------------------

  test("implicit keys are limited to 1024 characters"):
    val short = "k" * 1023 + ": v"
    val long = "k" * 1025 + ": v"
    assert(parse(short).isRight)
    assert(parse(long).isLeft)

  /** UTF-32 bytes by hand: some platforms (Scala.js) have no UTF-32 charset. */
  private def utf32(text: String, bigEndian: Boolean): Array[Byte] =
    text
      .flatMap: char =>
        val code = char.toInt
        val bytes =
          if bigEndian then Seq((code >> 24) & 0xff, (code >> 16) & 0xff, (code >> 8) & 0xff, code & 0xff)
          else Seq(code & 0xff, (code >> 8) & 0xff, (code >> 16) & 0xff, (code >> 24) & 0xff)
        bytes.map(_.toByte)
      .toArray

  test("byte input encodings are detected"):
    val text = "- a\n"
    val expected = parse(text)
    assertEquals(YamlParser.parseBytes(text.getBytes(StandardCharsets.UTF_8)), expected)
    assertEquals(YamlParser.parseBytes(text.getBytes(StandardCharsets.UTF_16LE)), expected)
    assertEquals(YamlParser.parseBytes(text.getBytes(StandardCharsets.UTF_16BE)), expected)
    assertEquals(YamlParser.parseBytes(utf32(text, bigEndian = false)), expected)
    assertEquals(YamlParser.parseBytes(utf32(text, bigEndian = true)), expected)

  test("a leading BOM is stripped for every encoding"):
    val text = "- a\n"
    val expected = parse(text)
    val bom8 = Array[Byte](0xef.toByte, 0xbb.toByte, 0xbf.toByte)
    val bom16le = Array[Byte](0xff.toByte, 0xfe.toByte)
    val bom16be = Array[Byte](0xfe.toByte, 0xff.toByte)
    val bom32le = Array[Byte](0xff.toByte, 0xfe.toByte, 0x00, 0x00)
    val bom32be = Array[Byte](0x00, 0x00, 0xfe.toByte, 0xff.toByte)
    assertEquals(YamlParser.parseBytes(bom8 ++ text.getBytes(StandardCharsets.UTF_8)), expected)
    assertEquals(YamlParser.parseBytes(bom16le ++ text.getBytes(StandardCharsets.UTF_16LE)), expected)
    assertEquals(YamlParser.parseBytes(bom16be ++ text.getBytes(StandardCharsets.UTF_16BE)), expected)
    assertEquals(YamlParser.parseBytes(bom32le ++ utf32(text, bigEndian = false)), expected)
    assertEquals(YamlParser.parseBytes(bom32be ++ utf32(text, bigEndian = true)), expected)

  test("Yaml.parse accepts a materialized character sequence"):
    assertEquals(Yaml.parse("a: 1\n".toSeq), Yaml.loadOne("a: 1\n"))

  // ---- Events and presentation --------------------------------------------

  test("event stream"):
    assertEquals(
      YamlParser.events("a: &x [1, b]\nc: *x\n"),
      Right(
        Vector(
          "+STR",
          "+DOC",
          "+MAP",
          "=VAL :a",
          "+SEQ [] &x",
          "=VAL :1",
          "=VAL :b",
          "-SEQ",
          "=VAL :c",
          "=ALI *x",
          "-MAP",
          "-DOC",
          "-STR"
        )
      )
    )

  test("event stream keeps tags and styles"):
    assertEquals(
      YamlParser.events("--- !tag \"x\""),
      Right(Vector("+STR", "+DOC ---", "=VAL <!tag> \"x", "-DOC", "-STR"))
    )

  test("emitter round-trips"):
    val inputs = Seq(
      "a: b\nc: [1, 2, {d: e}]\n",
      "- |\n  multi\n  line\n",
      "%YAML 1.2\n---\nfoo: &a {bar: baz}\nqux: *a\n",
      "\"quoted: value\"\n"
    )
    inputs.foreach: input =>
      Yaml
        .loadNodes(input)
        .foreach: docs =>
          val emitted = Yaml.presentNodes(docs)
          assertEquals(parse(emitted), parse(input), s"round-trip failed for:\n$input\nemitted:\n$emitted")

  test("load/present facade"):
    assertEquals(Yaml.loadOne("a: 1\n"), parse("a: 1\n").map(_.head))
    val input = "- x\n- 3\n"
    val docs = Yaml.loadNodes(input).toOption.get
    assertEquals(parse(Yaml.presentNodes(docs)), parse(input))

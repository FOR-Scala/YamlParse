package cua.li.ti.yaml.parser

import cua.li.ti.yaml.model.*

class YamlParserSuite extends munit.FunSuite:

  private def parseOk(input: String): Vector[YamlNode] =
    YamlParser.parse(input) match
      case Right(docs) => docs
      case Left(err)   => fail(s"expected success, got failure: $err\n--- input ---\n$input")

  private def parseFail(input: String): String =
    YamlParser.parse(input) match
      case Left(err)   => err.problem
      case Right(docs) => fail(s"expected failure, got: $docs\n--- input ---\n$input")

  private def one(input: String): YamlNode = parseOk(input).headOption.getOrElse(fail("no document"))

  test("plain scalar"):
    assertEquals(one("foo"), YamlStr("foo"): YamlNode)

  test("plain scalar with spaces"):
    assertEquals(one("foo bar baz"), YamlStr("foo bar baz"): YamlNode)

  test("single quoted"):
    assertEquals(one("'foo bar'"), YamlStr("foo bar"): YamlNode)

  test("single quoted escape"):
    assertEquals(one("'it''s'"), YamlStr("it's"): YamlNode)

  test("double quoted"):
    assertEquals(one("\"foo\\nbar\""), YamlStr("foo\nbar"): YamlNode)

  test("double quoted unicode escape"):
    assertEquals(one("\"\\u00e9\""), YamlStr("é"): YamlNode)

  test("block mapping"):
    val node = one("a: b\nc: d\n")
    assertEquals(node.asInstanceOf[YamlMapNode].key(YamlStr("a")), Some(YamlStr("b"): YamlNode))
    assertEquals(node.asInstanceOf[YamlMapNode].key(YamlStr("c")), Some(YamlStr("d"): YamlNode))

  test("block sequence"):
    assertEquals(one("- a\n- b\n"), YamlSeq(Seq(YamlStr("a"), YamlStr("b"))): YamlNode)

  test("flow sequence"):
    assertEquals(one("[a, b, c]"), YamlSeq(Seq(YamlStr("a"), YamlStr("b"), YamlStr("c"))): YamlNode)

  test("flow mapping"):
    val node = one("{a: b, c: d}")
    assertEquals(node.asInstanceOf[YamlMapNode].key(YamlStr("a")), Some(YamlStr("b"): YamlNode))

  test("nested mapping in sequence"):
    val node = one("- a: 1\n  b: 2\n- c: 3\n")
    val seq = node.asInstanceOf[YamlSeq]
    assertEquals(seq.values.length, 2)

  test("literal block scalar"):
    assertEquals(
      one("a: |\n  line1\n  line2\n"),
      YamlMap(scala.collection.mutable.LinkedHashMap(YamlStr("a") -> (YamlStr("line1\nline2\n"): YamlNode))): YamlNode
    )

  test("folded block scalar"):
    assertEquals(
      one("a: >\n  line1\n  line2\n"),
      YamlMap(scala.collection.mutable.LinkedHashMap(YamlStr("a") -> (YamlStr("line1 line2\n"): YamlNode))): YamlNode
    )

  test("document markers"):
    val docs = parseOk("---\na: b\n...\n---\nc: d\n")
    assertEquals(docs.length, 2)

  test("multiple documents"):
    val docs = parseOk("---\nfoo\n---\nbar\n")
    assertEquals(docs, Vector(YamlStr("foo"), YamlStr("bar")))

  test("anchor and alias"):
    val node = one("a: &x hello\nb: *x\n")
    val m = node.asInstanceOf[YamlMapNode]
    assertEquals(m.key(YamlStr("a")), Some(YamlStr("hello"): YamlNode))
    assertEquals(m.key(YamlStr("b")), Some(YamlStr("hello"): YamlNode))

  test("explicit tag is resolved by failsafe schema"):
    assertEquals(one("!!str foo"), YamlStr("foo"): YamlNode)

  test("empty input is an empty stream"):
    assertEquals(parseOk(""), Vector.empty[YamlNode])

  test("comment only input is an empty stream"):
    assertEquals(parseOk("# hello\n"), Vector.empty[YamlNode])

  test("invalid: tab indentation"):
    parseFail("a:\n\tb: c\n")

  private def str(input: String): String = one(input) match
    case YamlStr(s) => s
    case other      => fail(s"expected a string node, got $other")

  test("double quoted escapes"):
    assertEquals(str("\"\\x41\\u00e9\\U0001F601\""), "Aé😁")
    assertEquals(str("\"\\t\\n\\r\\0\\a\\b\\v\\f\\e\""), "\t\n\r\u0000\u0007\b\u000B\f\u001B")
    assertEquals(str("\"\\N\\_\\L\\P\""), "\u0085\u00A0\u2028\u2029")

  test("double quoted line folding"):
    assertEquals(str("\"a\n b\""), "a b")
    assertEquals(str("\"a\n\n b\""), "a\nb")
    assertEquals(str("\"a\\\n b\""), "ab")

  test("single quoted line folding"):
    assertEquals(str("'a\n b'"), "a b")
    assertEquals(str("'a\n\n b'"), "a\nb")

  test("plain multiline folding"):
    assertEquals(str("a\n b"), "a b")
    assertEquals(str("a\n\n b"), "a\nb")

  test("literal chomping"):
    assertEquals(str("|\n a\n\n"), "a\n")
    assertEquals(str("|-\n a\n\n"), "a")
    assertEquals(str("|+\n a\n\n"), "a\n\n")

  test("folded content"):
    assertEquals(str(">\n a\n b\n\n c\n"), "a b\nc\n")

  test("explicit indentation indicator"):
    assertEquals(str("|2\n   a\n"), " a\n")

  test("nested flow collections"):
    val node = one("[a, {b: c}, [d]]")
    assertEquals(
      node,
      YamlSeq(
        Seq(
          YamlStr("a"),
          YamlMap(scala.collection.mutable.LinkedHashMap(YamlStr("b") -> YamlStr("c"))),
          YamlSeq(Seq(YamlStr("d")))
        )
      ): YamlNode
    )

  test("flow sequence with trailing comma"):
    assertEquals(one("[a, b,]"), YamlSeq(Seq(YamlStr("a"), YamlStr("b"))): YamlNode)

  test("directives"):
    val docs = parseOk("%YAML 1.2\n%TAG !e! tag:example.com,2000:\n---\n!e!foo bar\n")
    assertEquals(docs.length, 1)

  test("document end marker with comment"):
    assertEquals(parseOk("---\na: b\n... # done\n").length, 1)

  test("empty document"):
    assertEquals(parseOk("---\n---\nx\n"), Vector(YamlNull(): YamlNode, YamlStr("x")))

  test("comments between entries"):
    val node = one("a: 1 # trailing\n# full line\nb: 2\n")
    val m = node.asInstanceOf[YamlMapNode]
    assertEquals(m.key(YamlStr("b")), Some(YamlInt(2): YamlNode))

  test("block scalar keep with trailing empty lines"):
    assertEquals(str("|+\n a\n\n\n"), "a\n\n\n")

  test("error cases are rejected"):
    parseFail("a: b: c\n")
    parseFail("[a, b\n")
    parseFail("a: [b\n")

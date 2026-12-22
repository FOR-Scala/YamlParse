package cua.li.ti.yaml.parser

import cua.li.ti.yaml.YamlError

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

  test("tabs are separation space, not indentation"):
    parseOk("a:\tb\n") // separation after a token
    parseOk("\t{}\n") // separation before a root flow node (Q5MG)
    parseFail("a:\n\tb: c\n") // tab used as indentation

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

  test("CRLF and CR-only line breaks match LF"):
    val lf = YamlParser.parse("a: b\nc: d\n")
    assertEquals(YamlParser.parse("a: b\r\nc: d\r\n"), lf)
    assertEquals(YamlParser.parse("a: b\rc: d\r"), lf)

  test("line breaks inside block scalars"):
    assertEquals(YamlParser.parse("a: |\r\n  x\r\n  y\r\n"), YamlParser.parse("a: |\n  x\n  y\n"))
    assertEquals(YamlParser.parse("a: >\r\n  x\r\n  y\r\n"), YamlParser.parse("a: >\n  x\n  y\n"))

  test("BOM at the start of a string input is accepted and stripped"):
    assertEquals(YamlParser.parse("\uFEFFa: b\n"), YamlParser.parse("a: b\n"))

  test("LS and PS are printable content, not line breaks"):
    assertEquals(one("x\u2028y\u2029"), YamlStr("x\u2028y\u2029"): YamlNode)

  test("NUL and DEL are rejected"):
    assert(YamlParser.parse("a: \u0000\n").isLeft)
    assert(YamlParser.parse("a: \u007f\n").isLeft)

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

  test("reserved directives are ignored"):
    assertEquals(parseOk("%FOO bar baz\n---\nx\n"), parseOk("---\nx\n"))

  test("directive parameters are kept apart from the name"):
    assertEquals(parseOk("%YAML 1.2\n---\nx\n"), parseOk("---\nx\n"))

  test("document end marker with comment"):
    assertEquals(parseOk("---\na: b\n... # done\n").length, 1)

  test("empty document"):
    assertEquals(parseOk("---\n---\nx\n"), Vector(YamlNull(): YamlNode, YamlStr("x")))

  test("comments between entries"):
    val node = one("a: 1 # trailing\n# full line\nb: 2\n")
    val m = node.asInstanceOf[YamlMapNode]
    assertEquals(m.key(YamlStr("b")), Some(YamlInt(2): YamlNode))

  test("comments require a line start or separation space"):
    assertEquals(parseOk("a: b # trailing\n# full line\nc: d\n"), parseOk("a: b\nc: d\n"))
    assertEquals(
      one("a: b#not-a-comment\n"),
      YamlMap(scala.collection.mutable.LinkedHashMap(YamlStr("a") -> (YamlStr("b#not-a-comment"): YamlNode))): YamlNode
    )

  test("parseBytes handles empty and truncated inputs"):
    assertEquals(YamlParser.parseBytes(Array[Byte]()), Right(Vector.empty[YamlNode]))
    val truncated = Seq(
      Array(0xef.toByte),
      Array(0xef.toByte, 0xbb.toByte),
      Array(0xff.toByte),
      Array(0xff.toByte, 0xfe.toByte),
      Array(0x00.toByte),
      Array(0x00.toByte, 0x00.toByte),
      Array(0x00.toByte, 0x00.toByte, 0xfe.toByte)
    )
    truncated.foreach(bytes => assert(YamlParser.detectEncoding(bytes) != null))
    truncated.foreach(bytes => YamlParser.parseBytes(bytes)) // must not throw

  test("encoding detection follows the first-character table"):
    import java.nio.charset.StandardCharsets
    def bytes(xs: Int*): Array[Byte] = xs.map(_.toByte).toArray
    // no BOM: zero positions must match the §5.2 table exactly
    assertEquals(YamlParser.detectEncoding(bytes(0x00, 0x41, 0x42, 0x43)), StandardCharsets.UTF_8)
    assertEquals(YamlParser.detectEncoding(bytes(0x41, 0x00, 0x42)), StandardCharsets.UTF_8)
    assertEquals(YamlParser.detectEncoding(bytes(0x41, 0x00, 0x42, 0x00)), StandardCharsets.UTF_16LE)
    assertEquals(YamlParser.detectEncoding(bytes(0x00, 0x41, 0x00, 0x42)), StandardCharsets.UTF_16BE)
    // UTF-32 charsets are not available on every platform (Scala.js): check the decoded text instead
    assertEquals(YamlParser.parseBytes(bytes(0x00, 0x00, 0x00, 0x41)), YamlParser.parse("A"))
    assertEquals(YamlParser.parseBytes(bytes(0x41, 0x00, 0x00, 0x00)), YamlParser.parse("A"))

  test("block scalar keep with trailing empty lines"):
    assertEquals(str("|+\n a\n\n\n"), "a\n\n\n")

  test("error cases are rejected"):
    parseFail("a: b: c\n")
    parseFail("[a, b\n")
    parseFail("a: [b\n")

  private def failure(input: String): YamlError =
    YamlParser.parse(input) match
      case Left(err) => err
      case Right(v)  => fail(s"expected a failure for '$input', got $v")

  test("parse failures carry a source mark"):
    val err = failure("a: [1, 2")
    assert(err.hasMark)
    assertEquals(err.line, 1)
    assertEquals(err.column, 4)
    assertEquals(err.source, "a: [1, 2")

  test("marks point at the failing line of multi-line input"):
    val err = failure("a: 1\nb: [2\nc: 3\n")
    assert(err.hasMark)
    assertEquals(err.line, 2)
    assertEquals(err.column, 4)
    assertEquals(err.source, "b: [2")

  test("problem marks on later lines"):
    val err = failure("a: 1\nb: 2\nc: [3\n")
    assert(err.hasMark)
    assertEquals(err.line, 3)
    assertEquals(err.column, 4)
    assert(err.toString.contains("c: [3"))

  test("failures at the first character point at it"):
    val err = failure("[")
    assert(err.hasMark)
    assertEquals(err.line, 1)
    assertEquals(err.column, 1)

  test("empty input is a valid empty stream, empty document is a semantic error"):
    assertEquals(YamlParser.parse(""), Right(Vector.empty))
    val err = YamlParser.parseDocument("").left.toOption.get
    assertEquals(err, YamlError.semantic("empty YAML stream"))
    assert(!err.hasMark)

  test("caret rendering points at the mark"):
    val err = failure("a: [1, 2")
    val rendered = err.toString
    assert(rendered.startsWith("1:4: "), rendered)
    assert(rendered.contains("a: [1, 2"))
    assert(rendered.contains("\n   ^"), rendered)

  test("semantic errors render without a mark"):
    val err = YamlError.semantic("boom")
    assertEquals(err.toString, "boom")
    assert(!err.hasMark)

  test("semantic errors from strict schemas keep their message"):
    import cua.li.ti.yaml.schema.YamlCoreSchema
    val strict = new YamlCoreSchema:
      override def allowDuplicateKeys: Boolean = false
    val err = YamlParser.parseWith(strict)("a: 1\na: 2\n").left.toOption.get
    assert(!err.hasMark)
    assert(err.problem.contains("duplicate"))
    assertEquals(err.toString, err.problem)

  test("composition errors carry no source mark"):
    val err = failure("*nope\n")
    assert(!err.hasMark)
    assert(err.problem.contains("unidentified alias"))

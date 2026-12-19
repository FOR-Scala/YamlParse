package cua.li.ti.yaml.parser

import cua.li.ti.yaml.YamlError
import cua.li.ti.yaml.model.*

/** Residual spec checks (§5 streams/characters, §6 breaks and directives, §3.1.3 error marks) that the yaml-test-suite
  * does not exercise directly.
  */
class ResidualSpecSuite extends munit.FunSuite:

  private def parse(input: String) = YamlParser.parse(input)

  test("CRLF and CR-only line breaks match LF"):
    val lf = parse("a: b\nc: d\n")
    assertEquals(parse("a: b\r\nc: d\r\n"), lf)
    assertEquals(parse("a: b\rc: d\r"), lf)

  test("line breaks inside block scalars"):
    assertEquals(parse("a: |\r\n  x\r\n  y\r\n"), parse("a: |\n  x\n  y\n"))
    assertEquals(parse("a: >\r\n  x\r\n  y\r\n"), parse("a: >\n  x\n  y\n"))

  test("BOM at the start of a string input is accepted and stripped"):
    assertEquals(parse("\uFEFFa: b\n"), parse("a: b\n"))

  test("LS and PS are printable content, not line breaks"):
    val expected: Either[YamlError, Vector[YamlNode]] = Right(Vector(YamlStr("x\u2028y\u2029")))
    assertEquals(parse("x\u2028y\u2029"), expected)

  test("NUL and DEL are rejected"):
    assert(parse("a: \u0000\n").isLeft)
    assert(parse("a: \u007f\n").isLeft)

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
    assertEquals(YamlParser.detectEncoding(bytes(0x00, 0x00, 0x00, 0x41)), StandardCharsets.UTF_32BE)
    assertEquals(YamlParser.detectEncoding(bytes(0x41, 0x00, 0x00, 0x00)), StandardCharsets.UTF_32LE)

  test("problem marks on later lines"):
    val err = YamlParser.parse("a: 1\nb: 2\nc: [3\n").left.toOption.get
    assert(err.hasMark)
    assertEquals(err.line, 3)
    assertEquals(err.column, 4)
    assert(err.toString.contains("c: [3"))

  test("reserved directives are ignored"):
    assertEquals(parse("%FOO bar baz\n---\nx\n"), parse("---\nx\n"))

  test("directive parameters are kept apart from the name"):
    assertEquals(parse("%YAML 1.2\n---\nx\n"), parse("---\nx\n"))

  test("tabs are separation space, not indentation"):
    assert(parse("a:\tb\n").isRight) // separation after a token
    assert(parse("\t{}\n").isRight) // separation before a root flow node (Q5MG)
    assert(parse("a:\n\tb: c\n").isLeft) // tab used as indentation

  test("comments require a line start or separation space"):
    assertEquals(parse("a: b # trailing\n# full line\nc: d\n"), parse("a: b\nc: d\n"))
    assertEquals(
      parse("a: b#not-a-comment\n"),
      Right(
        Vector(YamlMap(scala.collection.mutable.LinkedHashMap(YamlStr("a") -> (YamlStr("b#not-a-comment"): YamlNode))))
      )
    )

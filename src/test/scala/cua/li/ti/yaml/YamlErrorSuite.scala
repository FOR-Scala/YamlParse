package cua.li.ti.yaml

import cua.li.ti.yaml.parser.YamlParser

class YamlErrorSuite extends munit.FunSuite:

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

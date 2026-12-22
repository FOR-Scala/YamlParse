package cua.li.ti.yaml.emit

import cua.li.ti.yaml.Yaml
import cua.li.ti.yaml.model.*
import cua.li.ti.yaml.parser.{Json, YamlParser}

import java.time.ZonedDateTime
import scala.collection.mutable

class JsonEmitterSuite extends munit.FunSuite:

  private def map(entries: (YamlNode, YamlNode)*): YamlNode =
    YamlMap(mutable.LinkedHashMap(entries*))

  test("scalars and escaping"):
    assertEquals(Yaml.toJson(YamlStr("a \"b\"\n")), Right("\"a \\\"b\\\"\\n\""))
    assertEquals(Yaml.toJson(YamlInt(BigInt(42))), Right("42"))
    assertEquals(Yaml.toJson(YamlBool(true)), Right("true"))
    assertEquals(Yaml.toJson(YamlNull()), Right("null"))
    assertEquals(Yaml.toJson(YamlFloat(Right(BigDecimal("0.042")))), Right("0.042"))

  test("nested collections are indented"):
    val node = map(
      YamlStr("a") -> YamlSeq(Seq(YamlInt(1), YamlInt(2))),
      YamlStr("b") -> map(YamlStr("c") -> YamlNull())
    )
    assertEquals(
      Yaml.toJson(node),
      Right("""{
  "a": [
    1,
    2
  ],
  "b": {
    "c": null
  }
}""")
    )
    assertEquals(
      Yaml.toJson(node, 4),
      Right("""{
    "a": [
        1,
        2
    ],
    "b": {
        "c": null
    }
}""")
    )

  test("a non-positive indent emits compact JSON"):
    val node =
      map(YamlStr("a") -> YamlSeq(Seq(YamlInt(1), YamlInt(2))), YamlStr("b") -> map(YamlStr("c") -> YamlNull()))
    assertEquals(Yaml.toJson(node, 0), Right("""{"a":[1,2],"b":{"c":null}}"""))

  test("empty collections stay inline"):
    assertEquals(Yaml.toJson(map()), Right("{}"))
    assertEquals(Yaml.toJson(YamlSeq(Seq.empty)), Right("[]"))

  test("keys are read as text and must stay unique"):
    assertEquals(
      Yaml.toJson(map(YamlInt(1) -> YamlStr("x"))),
      Right("""{
  "1": "x"
}""")
    )
    assert(Yaml.toJson(map(YamlSeq(Seq(YamlInt(1))) -> YamlStr("x"))).isLeft)
    assert(Yaml.toJson(map(YamlInt(1) -> YamlStr("x"), YamlStr("1") -> YamlStr("y"))).isLeft)

  test("values JSON cannot represent are errors with their path"):
    val notANumber = Yaml.toJson(map(YamlStr("a") -> YamlFloat(Left(YamlNaN))))
    assert(notANumber.isLeft)
    assert(notANumber.left.exists(_.startsWith("$.a:")), notANumber)
    assert(Yaml.toJson(YamlAlias("anchor")).isLeft)

  test("yaml.org types are presented as strings"):
    assertEquals(
      Yaml.toJson(YamlTimestamp(ZonedDateTime.parse("2020-03-21T10:00:00Z"))),
      Right("\"2020-03-21T10:00Z\"")
    )
    assertEquals(Yaml.toJson(YamlBinary("hi".getBytes("UTF-8"))), Right("\"aGk=\""))

  test("sets and pairs become arrays"):
    assertEquals(Yaml.toJson(YamlSet(Set(YamlInt(1)))), Right("[\n  1\n]"))
    val pairs = YamlPairs(Seq(YamlKeyValue(YamlStr("a"), YamlInt(1)), YamlKeyValue(YamlStr("b"), YamlInt(2))))
    assertEquals(
      Yaml.toJson(pairs),
      Right("""[
  {
    "a": 1
  },
  {
    "b": 2
  }
]""")
    )

  test("an exponential BigDecimal stays a JSON number"):
    assertEquals(Yaml.toJson(YamlFloat(Right(BigDecimal("1E+2")))), Right("1E+2"))

  test("a non-finite float is text as a key but an error as a value"):
    assertEquals(Yaml.toJson(map(YamlFloat(Left(YamlNaN)) -> YamlStr("x"))), Right("{\n  \".nan\": \"x\"\n}"))
    assert(Yaml.toJson(YamlFloat(Left(YamlNaN))).isLeft)

  test("error paths bracket keys that are not plain names"):
    val node = map(YamlStr("a.b") -> map(YamlStr("c d") -> YamlFloat(Left(YamlNaN))))
    val error = Yaml.toJson(node).swap.getOrElse(fail("expected an error"))
    assert(error.startsWith("$[\"a.b\"][\"c d\"]:"), error)

  test("JSON output reads back as the same value"):
    val samples = Seq(
      "a: 1\nb: [x, 'y', true, null]\n",
      "lista:\n  - 1\n  - {k: v}\n",
      "texto: \"linha\\nquebrada\"\n"
    )
    samples.foreach: sample =>
      val node = YamlParser.parse(sample).toOption.get.head
      val json = Yaml.toJson(node).toOption.get
      assertEquals(Json.parse(json).map(_.normalized), Json.fromYaml(node).map(_.normalized), json)

package cua.li.ti.yaml

import cua.li.ti.yaml.format.*
import cua.li.ti.yaml.model.*

import java.io.{ByteArrayInputStream, StringReader}
import java.nio.charset.StandardCharsets

class YamlFacadeSuite extends munit.FunSuite:

  import DefaultYamlProtocol.given

  case class Config(name: String, count: Int, tags: List[String], note: Option[String] = None)
  given YamlFormat[Config] = derived

  test("dump writes a value and load reads it back"):
    val value = Config("5", 5, List("a", "b"), None)
    val text = Yaml.dump(value)
    assert(text.contains("'5'"), text) // an ambiguous string is quoted
    assertEquals(Yaml.load[Config](text), Right(value))

  test("dumpNode presents yaml.org types"):
    val binary = YamlBinary("hello".getBytes(StandardCharsets.UTF_8))
    assertEquals(Yaml.loadOne(Yaml.dumpNode(binary)), Right(binary): Either[YamlError, YamlNode])
    val set: YamlNode = YamlSet(Set(YamlStr("a"), YamlStr("b")))
    assertEquals(Yaml.loadOne(Yaml.dumpNode(set)), Right(set): Either[YamlError, YamlNode])

  test("load accepts bytes, streams and readers"):
    val bytes = "a: 1\n".getBytes(StandardCharsets.UTF_8)
    assertEquals(Yaml.load[Map[String, Int]](bytes), Right(Map("a" -> 1)))
    assertEquals(Yaml.load[Map[String, Int]](new ByteArrayInputStream(bytes)), Right(Map("a" -> 1)))
    assertEquals(Yaml.load[Map[String, Int]](new StringReader("a: 1\n")), Right(Map("a" -> 1)))
    assertEquals(Yaml.parseBytes(bytes), Yaml.loadAll("a: 1\n"))

  test("reader marks survive the byte and stream overloads"):
    case class Point(n: Int)
    given YamlFormat[Point] = derived
    val bytes = "n: nope\n".getBytes(StandardCharsets.UTF_8)
    Yaml.load[Point](bytes) match
      case Left(err) => assert(err.hasMark, err.toString)
      case Right(v)  => fail(s"unexpected: $v")

  test("loadOrThrow accepts bytes, streams and readers"):
    val text = "a: 1\n"
    assertEquals(Yaml.loadOrThrow[Map[String, Int]](text.getBytes(StandardCharsets.UTF_8)), Map("a" -> 1))
    assertEquals(
      Yaml.loadOrThrow[Map[String, Int]](new ByteArrayInputStream(text.getBytes(StandardCharsets.UTF_8))),
      Map("a" -> 1)
    )
    assertEquals(Yaml.loadOrThrow[Map[String, Int]](new StringReader(text)), Map("a" -> 1))
    intercept[YamlException](Yaml.loadOrThrow[Map[String, Int]]("a: nope\n".getBytes(StandardCharsets.UTF_8)))

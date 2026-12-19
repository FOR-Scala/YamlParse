package cua.li.ti.yaml.format

import cua.li.ti.yaml.model.*
import cua.li.ti.yaml.parser.YamlParser

import scala.collection.mutable
import scala.util.Success

class FormatSuite extends munit.FunSuite:

  import DefaultYamlProtocol.*
  import DefaultYamlProtocol.given

  case class Point(x: Int, y: Int)
  case class Person(name: String, age: Int, nickname: Option[String])
  case class Nested(id: Long, point: Point, tags: List[String])
  case class Pair(value: (Int, String))
  case class Nullable(value: Option[Int])

  test("product format round-trip"):
    val p = Point(3, 4)
    val node = p.toYaml
    assertEquals(node.as[Point], Success(p))

  test("product format with option"):
    val p = Person("ada", 36, Some("the countess"))
    assertEquals(p.toYaml.as[Person], Success(p))
    val q = Person("alan", 41, None)
    assertEquals(q.toYaml.as[Person], Success(q))

  test("nested product format"):
    val n = Nested(7L, Point(1, 2), List("a", "b"))
    assertEquals(n.toYaml.as[Nested], Success(n))

  test("tuple format uses a sequence"):
    val p = Pair((5, "five"))
    p.toYaml match
      case m: YamlMapNode =>
        assertEquals(m.key(YamlStr("value")), Some(YamlSeq(Seq(YamlInt(5), YamlStr("five"))): YamlNode))
      case other => fail(s"expected a map, got $other")
    assertEquals(p.toYaml.as[Pair], Success(p))

  test("none fields are omitted by default"):
    val node = Nullable(None).toYaml
    node match
      case m: YamlMapNode => assert(!m.has(YamlStr("value")))
      case other          => fail(s"expected a map, got $other")

  test("NullOptions renders none as null"):
    object WithNullOptions extends NullOptions with BasicFormats with CollectionFormats with LiftFormats:
      given YamlFormat[Nullable] = derived
    import WithNullOptions.*
    import WithNullOptions.given
    val node = Nullable(None).toYaml
    node match
      case m: YamlMapNode => assertEquals(m.key(YamlStr("value")), Some(YamlNull(): YamlNode))
      case other          => fail(s"expected a map, got $other")

  test("YamlNode format returns the node itself"):
    val node: YamlNode = YamlStr("x")
    assertEquals(node.as[YamlNode], Success(node))

  test("collection formats"):
    val list = List(1, 2, 3)
    assertEquals(list.toYaml.as[List[Int]], Success(list))
    val map = Map("a" -> 1, "b" -> 2)
    assertEquals(map.toYaml.as[Map[String, Int]], Success(map))
    val vector = Vector("x", "y")
    assertEquals(vector.toYaml.as[Vector[String]], Success(vector))

  test("parser feeds formats"):
    val doc = YamlParser.parseDocument("a: 1\nb: two\nc: [x, y]\n").toOption.get
    case class Config(a: Int, b: String, c: List[String])
    assertEquals(doc.as[Config], Success(Config(1, "two", List("x", "y"))))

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

  object Strict extends DefaultYamlProtocol
  object Lenient extends DefaultYamlProtocol:
    override protected def scalarPolicy: ScalarPolicy = ScalarPolicy.Lenient

  private def doc(input: String): YamlNode = YamlParser.parseDocument(input).toOption.get

  test("strict follows the tag"):
    import Strict.given
    assert(doc("[5]\n").as[List[String]].isFailure)
    case class Numbers(i: Int)
    given YamlFormat[Numbers] = derived
    assert(doc("i: '5'\n").as[Numbers].isFailure)

  test("lenient reads any scalar as text"):
    import Lenient.given
    assertEquals(doc("[5, true, 1.5]\n").as[List[String]], Success(List("5", "true", "1.5")))

  test("lenient reads numbers from text"):
    import Lenient.given
    case class Numbers(i: Int, d: Double, l: Long, b: BigInt, s: Short)
    given YamlFormat[Numbers] = derived
    assertEquals(
      doc("i: '5'\nd: '1.5'\nl: '10'\nb: '20'\ns: '3'\n").as[Numbers],
      Success(Numbers(5, 1.5, 10L, BigInt(20), 3.toShort))
    )

  test("lenient keeps a real integer as a number and rejects non-numeric text"):
    import Lenient.given
    case class Numbers(i: Int)
    given YamlFormat[Numbers] = derived
    assertEquals(doc("i: 5\n").as[Numbers], Success(Numbers(5)))
    assert(doc("i: nope\n").as[Numbers].isFailure)

  test("a real integer reads as a decimal"):
    case class Numbers(d: Double, f: Float, b: BigDecimal)
    given YamlFormat[Numbers] = derived
    assertEquals(doc("d: 5\nf: 2\nb: 7\n").as[Numbers], Success(Numbers(5.0, 2.0f, BigDecimal(7))))

  test("decimals accept non binary-exact values and reject overflow"):
    case class Numbers(d: Double, f: Float)
    given YamlFormat[Numbers] = derived
    assertEquals(doc("d: 0.042\nf: 0.042\n").as[Numbers], Success(Numbers(0.042, 0.042f)))
    assert(doc("d: 1e400\nf: 1\n").as[Numbers].isFailure)

  test("format combinators: xmap, orDefault and defaultOnNonMapping"):
    case class Wrapped(value: Int)
    val wrapped: YamlFormat[Wrapped] = summon[YamlFormat[Int]].xmap(Wrapped.apply)(_.value)
    assertEquals(doc("5\n").as[Wrapped](using wrapped), Success(Wrapped(5)))
    assertEquals(wrapped.write(Wrapped(3)), YamlInt(3): YamlNode)
    val withDefault: YamlFormat[Int] = summon[YamlFormat[Int]].orDefault(7)
    assertEquals(doc("~\n").as[Int](using withDefault), Success(7))
    val mapOnly: YamlFormat[Int] = summon[YamlFormat[Int]].defaultOnNonMapping(0)
    assertEquals(doc("- 1\n").as[Int](using mapOnly), Success(0))

  test("mutable collection formats keep the insertion order"):
    val buffer = mutable.ArrayBuffer(1, 2, 3)
    assertEquals(buffer.toYaml.as[mutable.ArrayBuffer[Int]], Success(buffer))
    val set = mutable.LinkedHashSet("b", "a")
    assertEquals(set.toYaml.as[mutable.LinkedHashSet[String]], Success(set))
    val map = mutable.LinkedHashMap("z" -> 1, "a" -> 2)
    assertEquals(map.toYaml.as[mutable.LinkedHashMap[String, Int]].map(_.toList), Success(map.toList))

  test("enum format reads and writes simple enums"):
    enum Color:
      case Red, Green, Blue
    given YamlFormat[Color] = enumFormat(Color.values)
    assertEquals(Color.Green.toYaml, YamlStr("Green"): YamlNode)
    assertEquals(doc("Blue\n").as[Color], Success(Color.Blue))
    assert(doc("Purple\n").as[Color].isFailure)

  test("a null node reads as an empty collection"):
    assertEquals(doc("~\n").as[List[Int]], Success(Nil))
    assertEquals(doc("~\n").as[Set[Int]], Success(Set.empty[Int]))
    assertEquals(doc("~\n").as[Map[String, Int]], Success(Map.empty[String, Int]))
    assertEquals(
      doc("~\n").as[mutable.LinkedHashMap[String, Int]],
      Success(mutable.LinkedHashMap.empty[String, Int])
    )

  test("enum format with an explicit wire name"):
    enum Dir:
      case Up, Down
    given YamlFormat[Dir] = enumFormat(Dir.values, _.toString.toLowerCase)
    assertEquals(Dir.Up.toYaml, YamlStr("up"): YamlNode)
    assertEquals(doc("down\n").as[Dir], Success(Dir.Down))
    assert(doc("sideways\n").as[Dir].isFailure)

  test("emap validates the conversion"):
    case class Even(value: Int)
    val even: YamlFormat[Even] =
      summon[YamlFormat[Int]].emap(i => if i % 2 == 0 then Right(Even(i)) else Left(s"odd: $i"))(_.value)
    assertEquals(doc("4\n").as[Even](using even), Success(Even(4)))
    assert(doc("3\n").as[Even](using even).isFailure)

  test("derivedWith uses an explicit configuration"):
    case class Named(longName: Int)
    val upper: YamlFormat[Named] =
      derivedWith[Named](DerivationConfig(fieldNaming = FieldNaming.Custom(_.toUpperCase)))
    assertEquals(doc("LONGNAME: 1\n").as[Named](using upper), Success(Named(1)))

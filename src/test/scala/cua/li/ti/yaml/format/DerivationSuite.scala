package cua.li.ti.yaml.format

import cua.li.ti.yaml.Yaml
import cua.li.ti.yaml.model.*
import cua.li.ti.yaml.parser.YamlParser

import scala.collection.mutable
import scala.util.{Failure, Success}

/** Mapping to user-defined classes: defaults, naming, strictness, sums. */
class DerivationSuite extends munit.FunSuite:

  sealed trait Shape
  case class Circle(radius: Int) extends Shape
  case class Square(side: Int) extends Shape
  case object Unknown extends Shape

  enum Color:
    case Red, Green

  case class Config(a: Int, b: Option[String])

  private def doc(input: String): YamlNode = YamlParser.parseDocument(input).toOption.get

  test("missing Option field defaults to None"):
    import DefaultYamlProtocol.given
    assertEquals(doc("a: 1\n").as[Config], Success(Config(1, None)))

  test("Option field present"):
    import DefaultYamlProtocol.given
    assertEquals(doc("a: 1\nb: hi\n").as[Config], Success(Config(1, Some("hi"))))

  test("DefaultValue given is used for missing fields"):
    import DefaultYamlProtocol.given
    given DefaultValue[Int] = DefaultValue(42)
    case class WithDefault(a: Int)
    assertEquals(doc("{}\n").as[WithDefault], Success(WithDefault(42)))

  test("snake_case field naming round-trips"):
    object Snake extends DefaultYamlProtocol:
      override protected def derivationConfig: DerivationConfig = DerivationConfig.snakeCase
    import Snake.given
    case class Renamed(firstName: String, lastName: String)
    val value = Renamed("Ada", "Lovelace")
    val node = value.toYaml
    assertEquals(
      node,
      YamlMap(
        mutable.LinkedHashMap(
          YamlStr("first_name") -> YamlStr("Ada"),
          YamlStr("last_name") -> YamlStr("Lovelace")
        )
      )
    )
    assertEquals(node.as[Renamed], Success(value))

  test("strict unknown keys are rejected"):
    object Strict extends DefaultYamlProtocol:
      override protected def derivationConfig: DerivationConfig = DerivationConfig.strict
    import Strict.given
    case class P(a: Int)
    doc("a: 1\nextra: 2\n").as[P] match
      case Failure(e: DeserializationException) => assert(e.msg.contains("extra"), e.msg)
      case other                                => fail(s"unexpected: $other")

  test("unknown keys are ignored by default"):
    import DefaultYamlProtocol.given
    case class P(a: Int)
    assertEquals(doc("a: 1\nextra: 2\n").as[P], Success(P(1)))

  test("product alternatives are nested under the alternative name"):
    import DefaultYamlProtocol.given
    val value: Shape = Circle(2)
    val node = value.toYaml
    assertEquals(
      node,
      YamlMap(
        mutable.LinkedHashMap(
          YamlStr("Circle") -> YamlMap(mutable.LinkedHashMap(YamlStr("radius") -> YamlInt(2)))
        )
      )
    )
    assertEquals(node.as[Shape], Success(value))

  test("singleton alternatives are the bare name"):
    import DefaultYamlProtocol.given
    assertEquals((Unknown: Shape).toYaml, YamlStr("Unknown"): YamlNode)
    assertEquals((YamlStr("Unknown"): YamlNode).as[Shape], Success(Unknown))

  test("enum singletons round-trip"):
    import DefaultYamlProtocol.given
    assertEquals((Color.Red: Color).toYaml, YamlStr("Red"): YamlNode)
    assertEquals((YamlStr("Red"): YamlNode).as[Color], Success(Color.Red))

  test("nested failures carry the field path"):
    import DefaultYamlProtocol.given
    case class Inner(n: Int)
    case class Outer(inner: Inner)
    doc("inner: {n: nope}\n").as[Outer] match
      case Failure(e: DeserializationException) => assertEquals(e.fieldNames, List("inner", "n"))
      case other                                => fail(s"unexpected: $other")

  test("Yaml.load parses and constructs"):
    import DefaultYamlProtocol.given
    assertEquals(Yaml.load[Config]("a: 1\nb: hi\n"), Right(Config(1, Some("hi"))))

  test("Yaml.load reports the field path in the error"):
    import DefaultYamlProtocol.given
    case class Inner(n: Int)
    case class Outer(inner: Inner)
    Yaml.load[Outer]("inner: {n: nope}\n") match
      case Left(err) => assert(err.problem.contains("inner.n"), err.problem)
      case Right(v)  => fail(s"unexpected: $v")

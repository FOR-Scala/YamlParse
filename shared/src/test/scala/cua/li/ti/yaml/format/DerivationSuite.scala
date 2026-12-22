package cua.li.ti.yaml.format

import cua.li.ti.yaml.{PlatformSupport, Yaml, YamlException}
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
      case Left(err) =>
        assertEquals(err.path, List("inner", "n"))
        assert(err.toString.startsWith("inner.n: "), err.toString)
      case Right(v) => fail(s"unexpected: $v")

  test("construction errors carry the source mark"):
    import DefaultYamlProtocol.given
    case class Inner(n: Int)
    case class Outer(inner: Inner)
    Yaml.load[Outer]("inner: {n: nope}\n") match
      case Left(err) =>
        assertEquals(err.path, List("inner", "n"))
        assert(err.hasMark, err.toString)
        assertEquals(err.line, 1)
        assertEquals(err.column, 12)
        assertEquals(err.source, "inner: {n: nope}")
      case Right(v) => fail(s"unexpected: $v")

  test("the source mark follows the failing sequence item"):
    import DefaultYamlProtocol.given
    case class Item(n: Int)
    case class Box(items: List[Item])
    Yaml.load[Box]("items:\n  - n: 1\n  - n: nope\n") match
      case Left(err) =>
        assertEquals(err.path, List("items", "[1]", "n"))
        assert(err.hasMark, err.toString)
        assertEquals(err.line, 3)
        assertEquals(err.source, "  - n: nope")
      case Right(v) => fail(s"unexpected: $v")

  test("sequence indices are part of the error path"):
    import DefaultYamlProtocol.given
    case class Item(n: Int)
    case class Box(items: List[Item])
    Yaml.load[Box]("items:\n  - n: 1\n  - n: nope\n") match
      case Left(err) =>
        assertEquals(err.path, List("items", "[1]", "n"))
        assert(err.toString.startsWith("items[1].n: "), err.toString)
      case Right(v) => fail(s"unexpected: $v")

  test("mapping keys are part of the error path"):
    import DefaultYamlProtocol.given
    case class Codes(códigos: Map[String, Int])
    Yaml.load[Codes]("códigos:\n  a: nope\n") match
      case Left(err) =>
        assertEquals(err.path, List("códigos", "[a]"))
        assert(err.toString.startsWith("códigos[a]: "), err.toString)
      case Right(v) => fail(s"unexpected: $v")

  test("case class parameter defaults fill missing fields"):
    assume(PlatformSupport.reflection)
    import DefaultYamlProtocol.given
    case class WithDefaults(a: Int = 42, b: String = "x", c: Option[Int] = Some(1))
    assertEquals(doc("{}\n").as[WithDefaults], Success(WithDefaults()))
    assertEquals(doc("a: 1\n").as[WithDefaults], Success(WithDefaults(a = 1)))
    assertEquals(doc("c: null\n").as[WithDefaults], Success(WithDefaults(c = None)))

  test("an explicit DefaultValue wins over the case class parameter default"):
    import DefaultYamlProtocol.given
    given DefaultValue[Int] = DefaultValue(7)
    case class WithDefault(a: Int = 42)
    assertEquals(doc("{}\n").as[WithDefault], Success(WithDefault(7)))

  test("a DefaultValue for another type is not used"):
    import DefaultYamlProtocol.given
    given DefaultValue[Int] = DefaultValue(7)
    case class Mixed(a: String)
    doc("{}\n").as[Mixed] match
      case Failure(e: DeserializationException) => assert(e.msg.contains("String"), e.msg)
      case other                                => fail(s"unexpected: $other")

  test("a missing required field fails with a deserialization error"):
    import DefaultYamlProtocol.given
    case class Required(a: Int)
    doc("{}\n").as[Required] match
      case Failure(e: DeserializationException) => assert(e.msg.contains("Int"), e.msg)
      case other                                => fail(s"unexpected: $other")

  test("the Option fallback does not shadow a case class parameter default"):
    assume(PlatformSupport.reflection)
    import DefaultYamlProtocol.given
    case class Optional(a: Option[Int] = Some(3))
    assertEquals(doc("{}\n").as[Optional], Success(Optional(Some(3))))
    assertEquals(doc("a: null\n").as[Optional], Success(Optional(None)))

  test("field aliases are read and the canonical key is written"):
    object Aliased extends DefaultYamlProtocol:
      override protected def derivationConfig: DerivationConfig =
        DerivationConfig.default.withAliases("penúltima", "penúltimo")
    import Aliased.given
    case class Arranjo(penúltima: Int = 8)
    assertEquals(doc("penúltimo: 6\n").as[Arranjo], Success(Arranjo(6)))
    assertEquals(doc("penúltima: 1\npenúltimo: 6\n").as[Arranjo], Success(Arranjo(6)))
    assertEquals(
      Arranjo(6).toYaml,
      YamlMap(mutable.LinkedHashMap(YamlStr("penúltima") -> YamlInt(6))): YamlNode
    )

  test("aliases are known keys under strict unknown-key checking"):
    object StrictAliased extends DefaultYamlProtocol:
      override protected def derivationConfig: DerivationConfig =
        DerivationConfig.strict.withAliases("penúltima", "penúltimo")
    import StrictAliased.given
    case class Arranjo(penúltima: Int = 8)
    assertEquals(doc("penúltimo: 6\n").as[Arranjo], Success(Arranjo(6)))

  test("custom field naming"):
    object Custom extends DefaultYamlProtocol:
      override protected def derivationConfig: DerivationConfig =
        DerivationConfig(fieldNaming = FieldNaming.Custom(_.toUpperCase))
    import Custom.given
    case class P(firstName: String)
    assertEquals(doc("FIRSTNAME: a\n").as[P], Success(P("a")))
    assertEquals(
      P("a").toYaml,
      YamlMap(mutable.LinkedHashMap(YamlStr("FIRSTNAME") -> YamlStr("a"))): YamlNode
    )

  test("FieldNaming.words is public"):
    assertEquals(FieldNaming.words("firstName"), List("first", "Name"))
    assertEquals(FieldNaming.words("first_name"), List("first", "name"))

  test("strict unknown keys suggest the closest key"):
    object Strict extends DefaultYamlProtocol:
      override protected def derivationConfig: DerivationConfig = DerivationConfig.strict
    import Strict.given
    case class P(name: String, age: Int)
    doc("nam: x\nage: 1\n").as[P] match
      case Failure(e: DeserializationException) =>
        assert(e.msg.contains("did you mean 'name'"), e.msg)
        assert(e.msg.contains("expected one of"), e.msg)
      case other => fail(s"unexpected: $other")

  test("null policy UseDefault falls back to the default"):
    object UseDefault extends DefaultYamlProtocol:
      override protected def derivationConfig: DerivationConfig =
        DerivationConfig(nullPolicy = NullPolicy.UseDefault)
    import UseDefault.given
    assume(PlatformSupport.reflection)
    case class U(a: Int = 42)
    assertEquals(doc("a: null\n").as[U], Success(U(42)))

  test("null policy Reject refuses an explicit null"):
    object Reject extends DefaultYamlProtocol:
      override protected def derivationConfig: DerivationConfig =
        DerivationConfig(nullPolicy = NullPolicy.Reject)
    import Reject.given
    case class R(a: Option[Int])
    doc("a: null\n").as[R] match
      case Failure(e: DeserializationException) => assert(e.msg.contains("null"), e.msg)
      case other                                => fail(s"unexpected: $other")

  test("loadOrThrow returns the value or throws a YamlException"):
    import DefaultYamlProtocol.given
    assertEquals(Yaml.loadOrThrow[Config]("a: 1\n"), Config(1, None))
    val error = intercept[YamlException](Yaml.loadOrThrow[Config]("a: nope\n"))
    assertEquals(error.error.path, List("a"))

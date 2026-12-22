package external.user

import cua.li.ti.yaml.PlatformSupport
import cua.li.ti.yaml.format.*
import cua.li.ti.yaml.model.*
import cua.li.ti.yaml.parser.YamlParser

import scala.util.{Success, Try}

/** Derivation and custom formats exercised from outside `cua.li.ti.yaml.format`.
  *
  * This is the guard for visibility leaks: inline derivation expands in user code, so anything it references must be
  * public. All the other derivation tests live inside the library package and would not catch a `private[format]`
  * member leaking into the expansion.
  */
class ExternalDerivationSuite extends munit.FunSuite:

  object Protocol extends DefaultYamlProtocol
  import Protocol.given

  case class Point(x: Int, y: Int) derives YamlFormat
  case class Config(name: String, point: Point, tags: List[String], note: Option[String] = None)
  given YamlFormat[Config] = derived

  case class WithDefault(a: Int = 7, b: String = "x")
  given YamlFormat[WithDefault] = derived

  /** A custom format written outside the library, using the public failure and path helpers. */
  case class Pair(first: Int, second: Int)
  given YamlFormat[Pair] = new YamlFormat[Pair]:
    def write(value: Pair): YamlNode = YamlSeq(Seq(YamlInt(value.first), YamlInt(value.second)))
    def read(node: YamlNode): Try[Pair] = node match
      case YamlSeq(values) if values.length == 2 =>
        for
          first <- FieldPath.atIndex(0)(values(0).as[Int])
          second <- FieldPath.atIndex(1)(values(1).as[Int])
        yield Pair(first, second)
      case other => DeserializationFailure("expected a pair", fieldNames = List("[pair]"))

  private def doc(input: String): YamlNode = YamlParser.parseDocument(input).toOption.get

  test("derives works from outside the library package"):
    assertEquals(Point(1, 2).toYaml.as[Point], Success(Point(1, 2)))
    assertEquals(doc("x: 1\ny: 2\n").as[Point], Success(Point(1, 2)))

  test("derived works from outside the library package"):
    val value = Config("a", Point(1, 2), List("x", "y"))
    assertEquals(value.toYaml.as[Config], Success(value))

  test("case class parameter defaults work from outside"):
    assume(PlatformSupport.reflection)
    assertEquals(doc("{}\n").as[WithDefault], Success(WithDefault()))

  test("custom formats can use FieldPath and DeserializationFailure"):
    assertEquals(doc("[1, 2]\n").as[Pair], Success(Pair(1, 2)))
    doc("[1, nope]\n").as[Pair] match
      case scala.util.Failure(e: DeserializationException) => assertEquals(e.fieldNames, List("[1]"))
      case other                                           => fail(s"unexpected: $other")

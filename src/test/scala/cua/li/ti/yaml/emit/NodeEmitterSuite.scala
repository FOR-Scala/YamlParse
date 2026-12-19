package cua.li.ti.yaml.emit

import cua.li.ti.yaml.graph.*
import cua.li.ti.yaml.model.YamlStr
import cua.li.ti.yaml.parser.YamlParser

/** Source-driven round-trip properties for [[NodeEmitter]]: for any YAML source that parses, emitting its
  * representation nodes and parsing the result again must reproduce the exact same event stream (which encodes styles,
  * anchors, aliases, tags and document markers).
  */
class NodeEmitterSuite extends munit.FunSuite:

  private def assertRoundTrip(input: String): Unit =
    val expected = YamlParser.events(input) match
      case Right(events) => events
      case Left(err)     => fail(s"corpus source does not parse: $err\n--- input ---\n$input")
    val emitted = YamlParser.parseNodes(input) match
      case Right(docs) => NodeEmitter.emitStream(docs)
      case Left(err)   => fail(s"parseNodes failed: $err\n--- input ---\n$input")
    assertEquals(
      YamlParser.events(emitted),
      Right(expected),
      s"--- input ---\n$input\n--- emitted ---\n$emitted"
    )

  // ---- Curated corpus -------------------------------------------------------

  private val curated: Seq[String] = Seq(
    // multiline plain scalars (folded by the parser)
    "plain: a b\n  c\n",
    "plain: a\n\n  b\n",
    "plain: a b\n\n  c d\n",
    "- plain\n  text\n- x\n",
    "k: word\n  another\n\n  last\n",
    // folded scalars with blank and more-indented lines
    "folded: >\n  a\n\n  b\n   c\n  d\n",
    "folded: >\n  a\n   b\n\n  c\n",
    "folded: >-\n  a\n\n",
    "folded: >+\n  a\n\n\n",
    // single-quoted scalars with embedded newlines and ''
    "sq: 'it''s a\n  multi line'\n",
    "sq: 'a\n\n  b'\n",
    "sq: 'a \n  b'\n",
    // double-quoted scalars
    "dq: \"a\n  b\"\n",
    "dq: \"a\\n\\t\\u00e9\"\n",
    // anchors and aliases inside flow collections
    "[&a {b: c}, *a]\n",
    "{x: &n [1, 2], y: *n}\n",
    "seq: [&first one, *first, two]\n",
    // explicit keys
    "? [a, b]\n: value\n",
    "? |\n  block key\n: v\n",
    "? >\n  folded key\n: v\n",
    // empty documents and markers
    "---\n---\n",
    "---\n...\n",
    "a\n...\n",
    "--- a\n--- b\n",
    // tagged/anchored block scalars
    "a: &x !!str |\n  text\n",
    "|-\n  a\n",
    "!!str >\n  folded\n",
    "&anchor |2\n   leading space\n",
    // block scalars with chomping and more-indented lines
    "a: |+\n  keep\n\n\n",
    "a: |2\n   more indented\n  normal\n",
    "a: >2\n   leading\n  normal\n",
    // nested collections
    "- a:\n    - b\n    - c\n  d: |\n    text\n",
    "a: {b: [c, {d: e}]}\n",
    // merge key is kept as an ordinary entry
    "<<: &base {x: 1}\n",
    // non-specific and verbatim tags
    "! 12\n",
    "!<tag:example.com,2000:foo> x\n"
  )

  test("curated corpus round-trips"):
    curated.foreach(assertRoundTrip)

  test("unsafe plain values are quoted, never emitted as structure"):
    // hand-built plain nodes can hold values that plain syntax cannot express:
    // they must be quoted instead of leaking into structure or losing characters
    val unsafe = Seq(
      " foo",
      "foo ",
      "a b ",
      "#foo",
      ":foo",
      "- a",
      "? a",
      "{a}",
      "[a]",
      "a: b",
      "a #b",
      "\tfoo",
      "a\nb",
      "a: b\nc"
    )
    unsafe.foreach: value =>
      val emitted = NodeEmitter.emitDocument(Document(ScalarNode(value, ScalarStyle.Plain)))
      assertEquals(YamlParser.parse(emitted), Right(Vector(YamlStr(value))), s"for '$value': $emitted")

  // ---- Seeded random corpus -------------------------------------------------

  private val words = Vector("a", "b", "word", "x-y", "1", "true", "no", "a:b", "x#y", "-", ":", "?x", "é")

  private def pick[A](r: scala.util.Random, xs: Seq[A]): A = xs(r.nextInt(xs.length))
  private def word(r: scala.util.Random): String = pick(r, words)

  private def randomPlain(r: scala.util.Random, indent: Int): String =
    val first = (0 until 1 + r.nextInt(3)).map(_ => word(r)).mkString(" ")
    r.nextInt(3) match
      case 0 => first + "\n" + " " * indent + word(r)
      case 1 => first + "\n\n" + " " * indent + word(r)
      case _ => first

  private def randomSingle(r: scala.util.Random, indent: Int): String =
    val pieces = Vector("a", "b c", "it''s", "x", "a''b", "1")
    val n = 1 + r.nextInt(3)
    val body = (0 until n).map(_ => pick(r, pieces)).mkString(if r.nextBoolean() then " " else "\n\n" + " " * indent)
    "'" + body + "'"

  private def randomDouble(r: scala.util.Random, indent: Int): String =
    val pieces = Vector("a", "b c", "\\n", "\\t", "\\\"", "é", "\\\\")
    val n = 1 + r.nextInt(3)
    val body = (0 until n).map(_ => pick(r, pieces)).mkString(if r.nextBoolean() then " " else "\n" + " " * indent)
    "\"" + body + "\""

  private def randomBlockLines(r: scala.util.Random, indent: Int): Vector[String] =
    (0 until 1 + r.nextInt(4)).map(_ => pick(r, Vector("", "a", " b", "c d", "  x", "e"))).toVector

  private def randomLiteral(r: scala.util.Random, indent: Int): String =
    val chomp = pick(r, Vector("", "-", "+"))
    val lines = randomBlockLines(r, indent) ++ Vector.fill(if chomp == "+" then r.nextInt(3) else 0)("")
    "|" + chomp + "\n" + lines.map(l => if l.isEmpty then "" else " " * indent + l).mkString("\n")

  private def randomFolded(r: scala.util.Random, indent: Int): String =
    val chomp = pick(r, Vector("", "-", "+"))
    val lines = randomBlockLines(r, indent) ++ Vector.fill(if chomp == "+" then r.nextInt(3) else 0)("")
    ">" + chomp + "\n" + lines.map(l => if l.isEmpty then "" else " " * indent + l).mkString("\n")

  private def randomScalar(r: scala.util.Random, indent: Int): String = r.nextInt(5) match
    case 0 => randomPlain(r, indent)
    case 1 => randomSingle(r, indent)
    case 2 => randomDouble(r, indent)
    case 3 => randomLiteral(r, indent)
    case _ => randomFolded(r, indent)

  private def randomFlowScalar(r: scala.util.Random): String = r.nextInt(4) match
    case 0 => pick(r, Vector("a", "b c", "1", "true"))
    case 1 => "'" + pick(r, Vector("a", "it''s", "b c")) + "'"
    case 2 => "\"" + pick(r, Vector("a", "b\\nc", "\\t")) + "\""
    case _ => pick(r, Vector("{k: v}", "[1, 2]"))

  private def randomDocument(r: scala.util.Random): String =
    val indent = 2
    r.nextInt(5) match
      case 0 => randomScalar(r, indent) + "\n"
      case 1 => (0 until 1 + r.nextInt(3)).map(_ => "- " + randomScalar(r, indent + 2)).mkString("\n") + "\n"
      case 2 => (0 until 1 + r.nextInt(3)).map(i => s"k$i: " + randomScalar(r, indent)).mkString("\n") + "\n"
      case 3 => "[" + (0 until r.nextInt(4)).map(_ => randomFlowScalar(r)).mkString(", ") + "]\n"
      case _ => "? " + randomScalar(r, indent) + "\n: value\n"

  test("seeded random corpus"):
    val random = new scala.util.Random(20261217L)
    var parsed = 0
    (0 until 400).foreach: _ =>
      val source = randomDocument(random)
      YamlParser.events(source) match
        case Right(expected) =>
          parsed += 1
          val emitted = YamlParser.parseNodes(source) match
            case Right(docs) => NodeEmitter.emitStream(docs)
            case Left(err)   => fail(s"parseNodes failed after parse succeeded: $err\n$source")
          assertEquals(
            YamlParser.events(emitted),
            Right(expected),
            s"--- source ---\n$source\n--- emitted ---\n$emitted"
          )
        case Left(_) => () // generator produced an invalid source; the property is conditional on parsing
    assert(parsed >= 50, s"only $parsed generated sources parsed, the corpus is too weak")

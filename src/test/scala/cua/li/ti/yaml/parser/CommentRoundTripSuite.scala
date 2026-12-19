package cua.li.ti.yaml.parser

import cua.li.ti.yaml.{FormatOptions, Yaml}
import cua.li.ti.yaml.graph.*

/** Round-trip of comments through the representation graph (§6.6), opt-in via [[FormatOptions.preserveComments]].
  */
class CommentRoundTripSuite extends munit.FunSuite:

  private val preserve = FormatOptions.preserveComments

  private def nodes(input: String, options: FormatOptions = preserve): Vector[Document] =
    Yaml.loadNodes(input, options) match
      case Right(docs) => docs
      case Left(err)   => fail(s"unexpected parse error: $err")

  private def roundTrip(input: String): String =
    Yaml.presentNodes(nodes(input), preserve)

  private def assertRoundTrip(input: String): Unit =
    val emitted = roundTrip(input)
    assertEquals(emitted, input)
    // the emitted text must parse again to the same graph
    assertEquals(nodes(emitted), nodes(input))

  test("comments are dropped by default"):
    val input = "# c\na: 1 # inline\n"
    val docs = nodes(input, FormatOptions.default)
    assert(!docs.exists(d => d.leadingComments.nonEmpty))
    assertEquals(Yaml.presentNodes(docs), "a: 1\n")

  test("document leading comment"):
    assertRoundTrip("# head\na: 1\n")

  test("inline comment on a mapping value"):
    assertRoundTrip("a: 1 # inline\n")

  test("leading comment between mapping entries"):
    assertRoundTrip("a: 1\n# before b\nb: 2\n")

  test("trailing comment after the last entry"):
    assertRoundTrip("a: 1\n# end\n")

  test("comments around sequence items"):
    assertRoundTrip("- a # one\n- b\n")

  test("leading comment of a nested mapping value"):
    assertRoundTrip("a:\n  # nested\n  b: 1\n")

  test("comment before the first entry"):
    assertRoundTrip("# first\na: 1\n")

  test("inline comment after a flow collection"):
    assertRoundTrip("[a, b] # flow\n")

  test("comments between documents"):
    assertRoundTrip("a: 1\n---\n# second\nb: 2\n")

  test("comment after explicit document end"):
    assertRoundTrip("a: 1\n...\n# after end\n")

  test("hash lines inside block scalars are content, not comments"):
    val input = "a: |\n  # not a comment\n  text\n"
    val doc = nodes(input).head
    val mapping = doc.node.asInstanceOf[MappingNode]
    val value = mapping.entries.head._2.asInstanceOf[ScalarNode]
    assertEquals(value.value, "# not a comment\ntext\n")
    assertEquals(value.comments, NodeComments())

  test("comments do not survive a parse without preservation"):
    val input = "a: 1 # c\n"
    def valueComments(docs: Vector[Document]): NodeComments =
      docs.head.node.asInstanceOf[MappingNode].entries.head._2.comments
    val withComments = valueComments(nodes(input))
    val without = valueComments(nodes(input, FormatOptions.default))
    assert(withComments.inline.nonEmpty)
    assertEquals(without, NodeComments())

  test("comments inside flow collections are dropped"):
    // documented limitation: flow collections have no comment attachment point
    val input = "a: [1, # inner\n  2]\n"
    val emitted = roundTrip(input)
    assert(!emitted.contains("# inner"), emitted)
    // the graph is otherwise unchanged
    assertEquals(nodes(emitted), nodes(input))

  test("comments around explicit key indicators survive"):
    // the comment may move to its own line, but the graph round-trips
    Seq("? a # key\n: b\n", "? # after question\na: b\n", "? a\n: b # value\n", "a: # after colon\n  b\n")
      .foreach: input =>
        val emitted = roundTrip(input)
        assertEquals(nodes(emitted), nodes(input), s"for ${input.replace("\n", "\\n")}: $emitted")

  test("comments inside flow collections are dropped"):
    // documented limitation: flow collections have no comment attachment point
    val input = "a: [1, # inner\n  2]\n"
    val emitted = roundTrip(input)
    assert(!emitted.contains("# inner"), emitted)
    // the graph is otherwise unchanged
    assertEquals(nodes(emitted), nodes(input))

  test("comments after block scalar headers are dropped"):
    val input = "a: | # header\n  text\n"
    val emitted = roundTrip(input)
    assert(!emitted.contains("# header"), emitted)
    assertEquals(nodes(emitted), nodes(input))

  test("comments after block scalar headers are dropped"):
    val input = "a: | # header\n  text\n"
    val emitted = roundTrip(input)
    assert(!emitted.contains("# header"), emitted)
    assertEquals(nodes(emitted), nodes(input))

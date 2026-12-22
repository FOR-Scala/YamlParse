package cua.li.ti.yaml.parser

import cua.li.ti.yaml.{FormatOptions, Yaml}
import cua.li.ti.yaml.emit.NodeEmitter
import cua.li.ti.yaml.graph.*
import cua.li.ti.yaml.model.{YamlNonSpecificTag, YamlVerbatimTag}

class RepresentationGraphSuite extends munit.FunSuite:

  private def docs(input: String): Vector[Document] =
    YamlParser.parseNodes(input).fold(err => fail(s"$err for $input"), _.map(Document.stripMarks))

  private def root(input: String): Node = docs(input).head.node

  private def mapEntries(node: Node): Vector[(Node, Node)] = node match
    case m: MappingNode => m.entries
    case other          => fail(s"expected a mapping, got $other")

  private def valueOf(input: String, key: String): Node =
    mapEntries(root(input))
      .collectFirst { case (ScalarNode(`key`, _, _, _, _, _, _), v) => v }
      .getOrElse(fail(s"missing $key"))

  test("scalar styles are preserved"):
    assertEquals(valueOf("k: plain\n", "k"), ScalarNode("plain", ScalarStyle.Plain): Node)
    assertEquals(valueOf("k: 'single'\n", "k"), ScalarNode("single", ScalarStyle.SingleQuoted): Node)
    assertEquals(valueOf("k: \"double\"\n", "k"), ScalarNode("double", ScalarStyle.DoubleQuoted): Node)
    assertEquals(valueOf("k: |\n  literal\n", "k"), ScalarNode("literal\n", ScalarStyle.Literal): Node)
    assertEquals(valueOf("k: >\n  folded\n", "k"), ScalarNode("folded\n", ScalarStyle.Folded): Node)

  test("source marks are captured"):
    val doc = YamlParser.parseNodes("k: plain\n").toOption.get.head
    val value = doc.node.asInstanceOf[MappingNode].entries.head._2
    assertEquals(value.mark.map(_.index), Some(3))

  test("collection styles are preserved"):
    assert(root("[a, b]").isInstanceOf[SequenceNode])
    assertEquals(root("[a, b]").asInstanceOf[SequenceNode].style, CollectionStyle.Flow)
    assertEquals(root("- a\n- b\n").asInstanceOf[SequenceNode].style, CollectionStyle.Block)
    assertEquals(root("{a: b}").asInstanceOf[MappingNode].style, CollectionStyle.Flow)
    assertEquals(root("a: b\n").asInstanceOf[MappingNode].style, CollectionStyle.Block)

  test("anchor and alias nodes are preserved"):
    val entries = mapEntries(root("a: &x 1\nb: *x\n"))
    val anchored = entries.collectFirst { case (ScalarNode("a", _, _, _, _, _, _), v) => v }.get
    assertEquals(anchored.anchor, Some("x"))
    val alias = entries.collectFirst { case (ScalarNode("b", _, _, _, _, _, _), v) => v }.get
    assertEquals(alias, AliasNode("x"): Node)

  test("tags are preserved as resolved URIs"):
    assertEquals(root("!<tag:example.com,2000:foo> x").tag, Some(YamlVerbatimTag("tag:example.com,2000:foo")))
    assertEquals(root("! x").tag, Some(YamlNonSpecificTag))
    assertEquals(root("!!str 1").tag, Some(YamlVerbatimTag("tag:yaml.org,2002:str")))

  test("document markers and directives are preserved"):
    val three = docs("---\na\n...\n")
    assertEquals(three.length, 1)
    assert(three.head.explicitStart)
    assert(three.head.explicitEnd)
    assert(!three.head.hasDirectives)

    val directive = docs("%YAML 1.2\n%TAG !e! tag:example.com,2000:\n---\n!e!foo bar\n")
    assertEquals(directive.length, 1)
    assert(directive.head.explicitStart)
    assert(directive.head.hasDirectives)

  test("multiple documents keep their own markers"):
    val stream = docs("---\na\n...\n---\nb\n")
    assertEquals(stream.length, 2)
    assert(stream.head.explicitEnd)
    assert(!stream(1).explicitEnd)
    assert(stream(1).explicitStart)

  test("empty stream is an empty vector"):
    assertEquals(docs(""), Vector.empty[Document])
    assertEquals(docs("# only a comment\n"), Vector.empty[Document])

  test("facade exposes the metadata model"):
    val input = "a: &x [1, 'b']\n"
    val nodes = Yaml.loadNodes(input).fold(err => fail(s"$err"), identity)
    assertEquals(nodes.map(Document.stripMarks), docs(input))
    val emitted = Yaml.presentNodes(nodes)
    assertEquals(YamlParser.events(emitted), YamlParser.events(input))

  test("presentNodes matches the emitter"):
    val nodes = docs("- a\n- b: |\n    text\n")
    assertEquals(Yaml.presentNodes(nodes), NodeEmitter.emitStream(nodes))

  private val preserve = FormatOptions.preserveComments

  private def nodes(input: String, options: FormatOptions = preserve): Vector[Document] =
    Yaml.loadNodes(input, options) match
      case Right(docs) => docs.map(Document.stripMarks)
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

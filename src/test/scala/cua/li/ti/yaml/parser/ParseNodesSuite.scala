package cua.li.ti.yaml.parser

import cua.li.ti.yaml.Yaml
import cua.li.ti.yaml.emit.NodeEmitter
import cua.li.ti.yaml.graph.*
import cua.li.ti.yaml.model.{YamlNonSpecificTag, YamlVerbatimTag}

class ParseNodesSuite extends munit.FunSuite:

  private def docs(input: String): Vector[Document] =
    YamlParser.parseNodes(input).fold(err => fail(s"$err for $input"), identity)

  private def root(input: String): Node = docs(input).head.node

  private def mapEntries(node: Node): Vector[(Node, Node)] = node match
    case m: MappingNode => m.entries
    case other          => fail(s"expected a mapping, got $other")

  private def valueOf(input: String, key: String): Node =
    mapEntries(root(input))
      .collectFirst { case (ScalarNode(`key`, _, _, _, _), v) => v }
      .getOrElse(fail(s"missing $key"))

  test("scalar styles are preserved"):
    assertEquals(valueOf("k: plain\n", "k"), ScalarNode("plain", ScalarStyle.Plain): Node)
    assertEquals(valueOf("k: 'single'\n", "k"), ScalarNode("single", ScalarStyle.SingleQuoted): Node)
    assertEquals(valueOf("k: \"double\"\n", "k"), ScalarNode("double", ScalarStyle.DoubleQuoted): Node)
    assertEquals(valueOf("k: |\n  literal\n", "k"), ScalarNode("literal\n", ScalarStyle.Literal): Node)
    assertEquals(valueOf("k: >\n  folded\n", "k"), ScalarNode("folded\n", ScalarStyle.Folded): Node)

  test("collection styles are preserved"):
    assert(root("[a, b]").isInstanceOf[SequenceNode])
    assertEquals(root("[a, b]").asInstanceOf[SequenceNode].style, CollectionStyle.Flow)
    assertEquals(root("- a\n- b\n").asInstanceOf[SequenceNode].style, CollectionStyle.Block)
    assertEquals(root("{a: b}").asInstanceOf[MappingNode].style, CollectionStyle.Flow)
    assertEquals(root("a: b\n").asInstanceOf[MappingNode].style, CollectionStyle.Block)

  test("anchor and alias nodes are preserved"):
    val entries = mapEntries(root("a: &x 1\nb: *x\n"))
    val anchored = entries.collectFirst { case (ScalarNode("a", _, _, _, _), v) => v }.get
    assertEquals(anchored.anchor, Some("x"))
    val alias = entries.collectFirst { case (ScalarNode("b", _, _, _, _), v) => v }.get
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
    assertEquals(nodes, docs(input))
    val emitted = Yaml.presentNodes(nodes)
    assertEquals(YamlParser.events(emitted), YamlParser.events(input))

  test("presentNodes matches the emitter"):
    val nodes = docs("- a\n- b: |\n    text\n")
    assertEquals(Yaml.presentNodes(nodes), NodeEmitter.emitStream(nodes))

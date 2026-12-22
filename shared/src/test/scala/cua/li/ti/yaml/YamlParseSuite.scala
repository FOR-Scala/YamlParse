package cua.li.ti.yaml

import cua.li.ti.yaml.model.*

class YamlParseSuite extends munit.FunSuite:

  private def node(text: String): YamlNode = Yaml.loadOne(text).toOption.get

  test("diff is None for equal ASTs"):
    val value = node("a: {b: [1, 2]}\n")
    assertEquals(YamlParse.diff(value, value), None)

  test("diff reports the path and both values"):
    val difference = YamlParse.diff(node("a: {b: [1, 2]}\n"), node("a: {b: [1, 3]}\n")).get
    assert(difference.contains("a.b[1]"), difference)
    assert(difference.contains("YamlInt(2)"), difference)
    assert(difference.contains("YamlInt(3)"), difference)

  test("diff reports missing and extra keys"):
    val difference = YamlParse.diff(node("a: 1\nb: 2\n"), node("a: 1\nc: 2\n")).get
    assert(difference.contains("b: missing"), difference)
    assert(difference.contains("c: only"), difference)

  test("diff reports sequence length changes"):
    val difference = YamlParse.diff(node("[1, 2]\n"), node("[1]\n")).get
    assert(difference.contains("sequence"), difference)

  test("assertRoundTrip accepts equivalent documents"):
    YamlParse.assertRoundTrip("a: 1\nb: [x, y]\n", "---\na: 1\nb:\n  - x\n  - y\n")

  test("assertRoundTrip fails with the diff"):
    val error = intercept[AssertionError](YamlParse.assertRoundTrip("a: 1\n", "a: 2\n"))
    assert(error.getMessage.contains("a:"), error.getMessage)

  test("assertRoundTrip fails on a document count change"):
    val error = intercept[AssertionError](YamlParse.assertRoundTrip("a: 1\n", "a: 1\n---\na: 1\n"))
    assert(error.getMessage.contains("document count"), error.getMessage)

  test("graph diff is None for equal graphs"):
    val graph = Yaml.loadNodes("a: [1, 2]\n").toOption.get
    assertEquals(YamlParse.diffGraph(graph, graph), None)

  test("graph diff reports style changes"):
    val plain = Yaml.loadNodes("a: x\n").toOption.get
    val quoted = Yaml.loadNodes("a: 'x'\n").toOption.get
    val difference = YamlParse.diffGraph(plain, quoted).get
    assert(difference.contains("style"), difference)

  test("graph diff reports comment changes"):
    val one = Yaml.loadNodes("# one\na: 1\n", FormatOptions.preserveComments).toOption.get
    val two = Yaml.loadNodes("# two\na: 1\n", FormatOptions.preserveComments).toOption.get
    val difference = YamlParse.diffGraph(one, two).get
    assert(difference.contains("Comments"), difference)

  test("graph diff reports anchor and tag changes"):
    val anchored = Yaml.loadNodes("a: &x 1\n").toOption.get
    val plain = Yaml.loadNodes("a: 1\n").toOption.get
    assert(YamlParse.diffGraph(anchored, plain).get.contains("anchor"))

  test("assertRoundTripGraph accepts the same graph"):
    YamlParse.assertRoundTripGraph("a: [1, 2]\n", "a: [1, 2]\n")

  test("assertRoundTripGraph rejects a presentation change"):
    intercept[AssertionError](YamlParse.assertRoundTripGraph("a: 'x'\n", "a: x\n"))

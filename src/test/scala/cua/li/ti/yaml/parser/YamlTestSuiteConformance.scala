package cua.li.ti.yaml.parser

import cua.li.ti.yaml.emit.NodeEmitter
import cua.li.ti.yaml.schema.YamlCoreSchema

import java.nio.file.{Files, Path, Paths}
import scala.jdk.CollectionConverters.*

/** Conformance against the official yaml-test-suite (data branch, vendored under src/test/resources/yaml-test-suite).
  *
  * For each case:
  *   - error-marked inputs must be rejected;
  *   - other inputs must parse, produce the expected event stream, re-emit to a stream with the same events and
  *     composed representation, and, when available, match `in.json` and round-trip `out.yaml`/`emit.yaml`.
  */
class YamlTestSuiteConformance extends munit.FunSuite:

  private val root = Paths.get("src/test/resources/yaml-test-suite")

  private def collect(dir: Path, id: String): Seq[(String, Path)] =
    if Files.exists(dir.resolve("in.yaml")) then Seq((id, dir))
    else if Files.isDirectory(dir) then
      Files
        .list(dir)
        .iterator
        .asScala
        .filter(p => Files.isDirectory(p) && !Files.isSymbolicLink(p))
        .toSeq
        .sortBy(_.getFileName.toString)
        .flatMap(p => collect(p, if id.isEmpty then p.getFileName.toString else s"$id/${p.getFileName}"))
    else Seq.empty

  private val cases: Seq[(String, Path)] =
    if Files.isDirectory(root) then collect(root, "") else Seq.empty

  private def firstDifference(
      actual: Vector[String],
      expected: Vector[String]
  ): Option[(Int, Option[String], Option[String])] =
    val i = actual.zip(expected).indexWhere { case (a, e) => a != e }
    if i >= 0 then Some((i + 1, expected.lift(i), actual.lift(i)))
    else if actual.length != expected.length then
      Some(
        (
          math.min(actual.length, expected.length) + 1,
          expected.lift(math.min(actual.length, expected.length)),
          actual.lift(math.min(actual.length, expected.length))
        )
      )
    else None

  cases.foreach:
    case (id, dir) =>
      test(id):
        val input = Files.readString(dir.resolve("in.yaml"))
        val expectError = Files.exists(dir.resolve("error"))
        val parsed = YamlParser.parse(input)

        if expectError then assert(parsed.isLeft, s"expected a parse error, got $parsed")
        else
          assert(parsed.isRight, s"unexpected parse error: $parsed")

          // Event stream
          val expectedEvents = Files.readAllLines(dir.resolve("test.event")).asScala.toVector
          assertEquals(YamlParser.events(input), Right(expectedEvents), "event stream mismatch")

          // Emit leg: the metadata-rich nodes must re-emit to the same events
          // and the same composed representation.
          YamlParser.parseNodes(input) match
            case Left(err)   => fail(s"parseNodes failed: $err")
            case Right(docs) =>
              val emitted = NodeEmitter.emitStream(docs)
              YamlParser.events(emitted) match
                case Left(err)           => fail(s"emitted stream does not parse: $err\n--- emitted ---\n$emitted")
                case Right(actualEvents) =>
                  firstDifference(actualEvents, expectedEvents).foreach:
                    case (line, expected, actual) =>
                      fail(
                        s"emitted event stream differs at line $line:\n  expected: ${expected.getOrElse("<end>")}\n  actual:   ${actual.getOrElse("<end>")}\n--- emitted ---\n$emitted"
                      )
              assertEquals(
                YamlParser.parse(emitted),
                parsed,
                s"emitted stream does not compose to the same AST\n--- emitted ---\n$emitted"
              )

          // JSON payload (only when in.json is a single valid JSON value)
          val jsonFile = dir.resolve("in.json")
          if Files.exists(jsonFile) then
            Json.parse(Files.readString(jsonFile)) match
              case Right(expectedJson) =>
                val actualJson = YamlParser
                  .parseWith(new YamlCoreSchema)(input)
                  .left
                  .map(_.problem)
                  .flatMap(_.headOption.toRight("empty document"))
                  .flatMap(Json.fromYaml)
                assertEquals(actualJson.map(_.normalized), Right(expectedJson.normalized), "JSON payload mismatch")
              case Left(_) => () // the suite file is not a single JSON value

          // out.yaml / emit.yaml must load to the same representation
          Seq("out.yaml", "emit.yaml").foreach: name =>
            val file = dir.resolve(name)
            if Files.exists(file) then
              assertEquals(YamlParser.parse(Files.readString(file)), parsed, s"$name does not round-trip")

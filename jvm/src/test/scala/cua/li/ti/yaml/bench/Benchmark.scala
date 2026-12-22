package cua.li.ti.yaml.bench

import cua.li.ti.yaml.compose.Composer
import cua.li.ti.yaml.parser.{JsonFastParser, YamlParser}
import cua.li.ti.yaml.schema.YamlTypesSchema
import io.kaitai.yaml.YamlParser as KaitaiYaml
import org.virtuslab.yaml.parseManyYamls as virtusParseMany
import org.yaml.snakeyaml.Yaml

import jdk.jfr.Recording
import jdk.jfr.consumer.RecordingFile

import java.io.StringReader
import java.nio.file.{Files, Paths}
import java.util.Locale
import scala.collection.mutable
import scala.jdk.CollectionConverters.*
import scala.util.Random

/** Micro-benchmark comparing YamlParse with SnakeYAML (the reference Java implementation) on identical inputs, plus a
  * stage breakdown for YamlParse.
  *
  * Measurement protocol (hand-rolled, no JMH dependency):
  *   - each operation is calibrated to batches of at least `targetNs`,
  *   - YamlParse and SnakeYAML samples are interleaved (ABBA) to share JIT/GC conditions,
  *   - the reported value is the median of several batched samples.
  *
  * Stages:
  *   - parse/compose: `YamlParser.parseNodes` vs `Yaml.composeAll`
  *   - load: `YamlParser.parse` vs `Yaml.loadAll`
  *   - YamlParse breakdown: parseNodes / compose-only / full parse
  *
  * Run with:
  * {{{
  * sbt "Test/runMain cua.li.ti.yaml.bench.Benchmark"
  * }}}
  */
object Benchmark:

  private final case class Sample(medianNs: Double, minNs: Double):
    def ms: Double = medianNs / 1e6

  private object Sample:
    def of(values: Seq[Double]): Sample =
      val sorted = values.sorted
      Sample(sorted(sorted.length / 2), sorted.head)

  // Prevents the JIT from eliminating the measured work (volatile: a plain
  // field that is never read can have its stores optimized away).
  @volatile private var sink: Any = null

  private val targetNs = 30_000_000L

  private def run(op: => Any, iterations: Int): Long =
    val t0 = System.nanoTime()
    var i = 0
    while i < iterations do
      sink = op
      i += 1
    System.nanoTime() - t0

  /** Reaches steady state first: a cold op can be orders of magnitude slower than its JIT-warmed self, which would
    * poison the batch calibration.
    */
  private def calibrate(op: => Any, budgetNs: Long = 300_000_000L): Int =
    val deadline = System.nanoTime() + budgetNs
    while System.nanoTime() < deadline do run(op, 1)
    var iterations = 1
    var elapsed = run(op, iterations)
    while elapsed < targetNs && iterations < (1 << 22) do
      iterations *= 2
      elapsed = run(op, iterations)
    iterations

  private def measureOne(op: => Any, samples: Int = 10): Sample =
    val iterations = calibrate(op)
    Sample.of((0 until samples).map(_ => run(op, iterations).toDouble / iterations))

  /** A reference YAML parser compared in the parse stage. `parse` runs it; `accepts` says whether the result means the
    * document is inside the parser's supported YAML subset, so unsupported documents are never timed.
    */
  private final case class ReferenceParser(
      name: String,
      ratioLabel: String,
      parse: String => Any,
      accepts: Any => Boolean
  )

  /** The extra reference parsers: VirtusLab scala-yaml (full YAML 1.2 node parse) and Kaitai YAML (a practical subset
    * of YAML 1.2). Their coverage differs from YamlParse's, so their ratios are informational only.
    */
  private val referenceParsers: Seq[ReferenceParser] = Seq(
    ReferenceParser(
      "scala-yaml",
      "YP/VL",
      in => virtusParseMany(in),
      {
        case _: Right[?, ?] => true
        case _              => false
      }
    ),
    ReferenceParser(
      "Kaitai YAML",
      "YP/KY",
      in => KaitaiYaml.parse(in),
      {
        case _: fastparse.Parsed.Success[?] => true
        case _                              => false
      }
    )
  )

  /** Runs a reference parser, returning its result only when the document is supported. Exceptions count as
    * unsupported, so a third-party parser can never abort the benchmark.
    */
  private def tryReference(p: ReferenceParser, in: String): Option[Any] =
    try
      val result = p.parse(in)
      if p.accepts(result) then Some(result) else None
    catch case _: Exception => None

  /** Interleaved (ABBA) comparison of two operations. */
  private def compare(yp: => Any, sy: => Any, samples: Int = 10): (Sample, Sample) =
    val ypIterations = calibrate(yp)
    val syIterations = calibrate(sy)
    val ypSamples = mutable.ArrayBuffer.empty[Double]
    val sySamples = mutable.ArrayBuffer.empty[Double]
    var round = 0
    while round < samples do
      if round % 2 == 0 then
        ypSamples += run(yp, ypIterations).toDouble / ypIterations
        sySamples += run(sy, syIterations).toDouble / syIterations
      else
        sySamples += run(sy, syIterations).toDouble / syIterations
        ypSamples += run(yp, ypIterations).toDouble / ypIterations
      round += 1
    (Sample.of(ypSamples.toSeq), Sample.of(sySamples.toSeq))

  /** Bytes allocated and GC pause time per iteration, from JFR events.
    *
    * `jdk.ObjectAllocationSample` reports weighted samples, so the sum estimates the allocated bytes independently of
    * TLAB sizing (TLAB events vanish once the thread owns a large TLAB). The estimate is approximate; it is meant to
    * compare libraries, not to be exact. A steady-state warmup runs before the recording starts. Runs in its own
    * recording, never interleaved with timing samples.
    */
  private def allocatedBytes(op: => Any, iterations: Int): (Double, Double) =
    var w = 0
    while w < 20 do
      sink = op
      w += 1
    val recording = new Recording()
    recording.enable("jdk.ObjectAllocationSample")
    recording.enable("jdk.GarbageCollection")
    recording.start()
    var i = 0
    while i < iterations do
      sink = op
      i += 1
    recording.stop()
    val path = Files.createTempFile("yaml-alloc", ".jfr")
    try
      recording.dump(path)
      val file = new RecordingFile(path)
      try
        val threadName = Thread.currentThread().getName
        var total = 0L
        var pauses = 0L
        while file.hasMoreEvents do
          val event = file.readEvent()
          event.getEventType.getName match
            case "jdk.ObjectAllocationSample" =>
              val thread = event.getThread
              if thread != null && thread.getJavaName == threadName then total += event.getLong("weight")
            case "jdk.GarbageCollection" =>
              pauses += event.getDuration("sumOfPauses").toNanos
            case _ => ()
        (total.toDouble / iterations, pauses.toDouble / iterations)
      finally file.close()
    finally
      Files.deleteIfExists(path)
      recording.close()

  // ---- formatting -----------------------------------------------------------

  private def fmt(pattern: String, args: Any*): String =
    String.format(Locale.ROOT, pattern, args.map(_.asInstanceOf[AnyRef])*)

  private def time(ns: Double): String =
    if ns < 1e3 then fmt("%.0fns", Double.box(ns))
    else if ns < 1e6 then fmt("%.2fus", Double.box(ns / 1e3))
    else fmt("%.2fms", Double.box(ns / 1e6))

  private def bytes(n: Double): String =
    if n < 1024 then fmt("%.0fB", Double.box(n))
    else if n < 1024 * 1024 then fmt("%.1fkB", Double.box(n / 1024))
    else fmt("%.1fMB", Double.box(n / (1024 * 1024)))

  private def header(nameWidth: Int = 42): Unit =
    println(
      fmt(s"%-${nameWidth}s %9s %11s %11s %11s %7s", "benchmark", "bytes", "YamlParse", "SnakeYAML", "YP min", "YP/SY")
    )

  private def row(name: String, size: Int, yp: Sample, sy: Sample): Unit =
    println(
      fmt(
        "%-42s %9d %11s %11s %11s %7.2f",
        name,
        Int.box(size),
        time(yp.medianNs),
        time(sy.medianNs),
        time(yp.minNs),
        Double.box(yp.medianNs / sy.medianNs)
      )
    )

  // ---- corpus ---------------------------------------------------------------

  /** Fixed seed: every run measures exactly the same documents, so the ratios stay comparable across runs (the release
    * protocol medians five runs of the same inputs).
    */
  private val Fuzz = new Random(20261221)

  private val FuzzWords = Vector("alpha", "bravo", "café", "naïve", "日本", "λambda", "emoji🎯")

  /** A short random scalar, biased to keep the synthetic documents at their original size. */
  private def fuzzShort(i: Int): String =
    Fuzz.nextInt(10) match
      case 0 => s"plain-$i"
      case 1 => s"$i"
      case 2 => s"$i.${(i * 7) % 10}"
      case 3 => s"0x${Integer.toHexString(i)}"
      case 4 => s"0b${Integer.toBinaryString(i % 16)}"
      case 5 => "true"
      case 6 => "~"
      case 7 => s"2026-01-${(i % 9) + 1}"
      case 8 => s"${FuzzWords(i % FuzzWords.length)} $i"
      case _ => s"'q $i'"

  /** A random scalar covering the YAML scalar styles: plain, single/double quoted (with escapes), unicode, and the core
    * schema types. Always valid in a block value position.
    */
  private def fuzzValue(i: Int): String =
    Fuzz.nextInt(12) match
      case 0  => fuzzShort(i)
      case 1  => s"0o${i % 8}"
      case 2  => "null"
      case 3  => s"2026-01-${(i % 9) + 1}T12:3${i % 10}:00Z"
      case 4  => s"\"unicode ${FuzzWords(i % FuzzWords.length)} $i\""
      case 5  => s"\"escaped \\n line \\t tab \\\"q\\\" back\\\\slash $i\""
      case 6  => s"'single ''quoted'' #not-a-comment $i'"
      case 7  => s"long-string-${"x" * (8 + i % 24)}-$i"
      case 8  => s"\"${java.util.Base64.getEncoder.encodeToString(s"blob-$i-${i * 31}".getBytes)}\""
      case 9  => s"http://example.com/$i?q=${i % 7}&lang=en"
      case 10 => s"-dash-${i} and more"
      case _  => s"percent %$i% done"

  /** A random mapping key: plain, quoted, kebab-case, dotted or CamelCase. */
  private def fuzzKey(i: Int): String =
    Fuzz.nextInt(6) match
      case 0 => s"key$i"
      case 1 => s"\"quoted key $i\""
      case 2 => s"'single $i'"
      case 3 => s"kebab-case-$i"
      case 4 => s"dotted.key.$i"
      case _ => s"CamelKey$i"

  private def largeMapping(n: Int): String =
    (0 until n).map(i => s"${fuzzKey(i)}: ${fuzzShort(i)}\n").mkString

  private def largeSequence(n: Int): String =
    (0 until n).map(i => s"- ${fuzzShort(i)}\n").mkString

  private def deepNesting(depth: Int): String =
    val sb = new StringBuilder
    (0 until depth).foreach(i => sb.append("  " * i).append(s"k$i:\n"))
    sb.append("  " * depth).append("leaf\n")
    sb.toString

  private def longLiteral(lines: Int): String =
    val sb = new StringBuilder("text: |\n")
    (0 until lines).foreach: _ =>
      sb.append("  ").append(("lorem ipsum dolor sit amet " * 4).take(72)).append('\n')
    sb.toString

  private def flowHeavy(n: Int): String =
    "[" + (0 until n).map(i => s"{a: $i, b: [x, y, z]}").mkString(", ") + "]\n"

  // Realistic configuration profiles, generated at a given size.

  private def composeDoc(services: Int): String =
    val sb = new StringBuilder(
      "version: \"3.9\"\nx-defaults: &defaults\n  restart: unless-stopped\n  logging:\n    driver: json-file\n    options: {max-size: \"10m\", max-file: \"3\"}\nservices:\n"
    )
    (0 until services).foreach: i =>
      sb.append(s"""  svc$i:
                   |    <<: *defaults
                   |    image: registry.example.com/team/service-$i:1.4.$i
                   |    fuzz: ${fuzzValue(i)}
                   |    ports:
                   |      - "$i:8080"
                   |    environment:
                   |      - DEBUG=false
                   |      - TZ=UTC
                   |      - DATABASE_URL=postgres://db:5432/app
                   |    command: >
                   |      java -jar app.jar --port 8080
                   |      --profile prod
                   |    healthcheck:
                   |      test: ["CMD", "curl", "-f", "http://localhost:8080/health"]
                   |      interval: 30s
                   |      retries: 3
                   |""".stripMargin)
    sb.append("volumes:\n  data: {}\n")
    sb.toString

  private def k8sDoc(deployments: Int): String =
    val sb = new StringBuilder
    (0 until deployments).foreach: i =>
      sb.append(s"""apiVersion: apps/v1
                     |kind: Deployment
                     |metadata:
                     |  name: app-$i
                     |  namespace: production
                     |  labels: {app: app-$i, tier: backend}
                     |  annotations:
                     |    team: platform
                     |    version: ${fuzzValue(i)}
                     |spec:
                     |  replicas: ${i % 5 + 1}
                     |  selector:
                     |    matchLabels: {app: app-$i}
                     |  template:
                     |    metadata:
                     |      labels: {app: app-$i}
                     |    spec:
                     |      containers:
                     |        - name: app
                     |          image: registry.example.com/app:$i
                     |          ports: [{containerPort: 8080}]
                     |          env:
                     |            - name: LOG_LEVEL
                     |              value: ${fuzzValue(i)}
                     |            - name: ENABLED
                     |              value: ${fuzzValue(i)}
                     |          resources:
                     |            limits: {cpu: 500m, memory: 512Mi}
                     |            requests: {cpu: 100m, memory: 128Mi}
                     |---
                     |""".stripMargin)
    sb.toString

  private def actionsDoc(jobs: Int): String =
    val sb = new StringBuilder(
      "name: CI\non: [push, pull_request]\nenv:\n  JAVA_VERSION: '21'\n  CACHE_VERSION: 3\njobs:\n"
    )
    (0 until jobs).foreach: i =>
      sb.append(s"""  build-$i:
                   |    runs-on: [self-hosted, linux, x64]
                   |    steps:
                   |      - uses: actions/checkout@v4
                   |      - name: Setup Java
                   |        uses: actions/setup-java@v4
                   |        with:
                   |          distribution: temurin
                   |          java-version: '$${{ env.JAVA_VERSION }}'
                   |      - name: Build $i
                   |        run: |
                   |          sbt -batch "testOnly module$i.*"
                   |          echo ${fuzzValue(i)}
                   |          echo done
                   |      - name: Upload
                   |        if: always()
                   |        uses: actions/upload-artifact@v4
                   |        with: {name: reports-$i, path: target/reports}
                   |""".stripMargin)
    sb.toString

  private def springDoc(sections: Int): String =
    val sb = new StringBuilder(
      "server:\n  port: 8080\n  shutdown: graceful\nspring:\n  application:\n    name: sample\n  datasource:\n    url: jdbc:postgresql://localhost:5432/app\n    username: app\n    password: secret\n    hikari:\n      maximum-pool-size: 10\n      connection-timeout: 30000\ncustom:\n"
    )
    (0 until sections).foreach: i =>
      sb.append(s"""  feature$i:
                   |    enabled: ${i % 2 == 0}
                   |    retries: ${i % 7}
                   |    timeout: ${i + 1}s
                   |    fuzz: ${fuzzValue(i)}
                   |    endpoints:
                   |      - https://api$i.example.com/v1
                   |      - https://api$i.example.com/v2
                   |    description: >
                   |      feature $i handles requests
                   |      for the sample service
                   |""".stripMargin)
    sb.toString

  private def suiteDocuments(expectError: Boolean): Vector[String] =
    val root = Paths.get("src/test/resources/yaml-test-suite")
    if !Files.isDirectory(root) then Vector.empty
    else
      val stream = Files.walk(root)
      try
        stream
          .iterator()
          .asScala
          .filter(p => p.getFileName.toString == "in.yaml" && Files.exists(p.getParent.resolve("error")) == expectError)
          .toVector
          .sortBy(_.toString)
          .map(Files.readString(_))
      finally stream.close()

  private def suiteInputs: Vector[String] = suiteDocuments(expectError = false)

  /** Real-world YAML collected by `bench/collect_corpus.py`, grouped by class (the parent directory name: workflows,
    * k8s, compose, config, other). Empty when the corpus has not been collected.
    */
  private def corpusDocuments: Vector[(String, String)] =
    val root = Paths.get("src/test/resources/real-corpus")
    if !Files.isDirectory(root) then Vector.empty
    else
      val stream = Files.walk(root)
      try
        stream
          .iterator()
          .asScala
          .filter(Files.isRegularFile(_))
          .filter { p =>
            val name = p.getFileName.toString
            name.endsWith(".yaml") || name.endsWith(".yml")
          }
          .toVector
          .sortBy(_.toString)
          .map: p =>
            val parent = Option(p.getParent.getFileName).map(_.toString).getOrElse("other")
            (if parent == "real-corpus" then "other" else parent) -> Files.readString(p)
      finally stream.close()

  // ---- sections -------------------------------------------------------------

  /** Checks the ratio targets: geomean <= 1 and each case <= 1. */
  private def targetSummary(rows: Seq[(String, Int, Double)]): Unit =
    if rows.nonEmpty then
      val geomean = math.exp(rows.map(r => math.log(r._3)).sum / rows.size)
      println(
        fmt("geomean YP/SY = %.2f (target <= 1) -> %s", Double.box(geomean), if geomean <= 1 then "ok" else "OVER")
      )
      val violations = rows.filter { case (_, _, ratio) => ratio > 1.0 }
      if violations.isEmpty then println("per-case: all <= 1x -> ok")
      else
        violations.foreach:
          case (label, _, ratio) =>
            println(fmt("per-case OVER: %s %.2fx", label, Double.box(ratio)))

  private def comparisonSection(
      snake: Yaml,
      name: String,
      ypOp: String => Any,
      syOp: String => Any,
      documents: Seq[(String, String)]
  ): Map[String, Sample] =
    println(name)
    header()
    val ypSamples = mutable.Map.empty[String, Sample]
    val rows = documents.map:
      case (label, input) =>
        val (yp, sy) = compare(ypOp(input), syOp(input))
        row(label, input.length, yp, sy)
        ypSamples(label) = yp
        (label, input.length, yp.medianNs / sy.medianNs)
    targetSummary(rows)
    println()
    ypSamples.toMap

  /** Informational comparison with the extra reference parsers. Unsupported documents are reported as `n/a` and
    * excluded; no ratio target is enforced (their YAML coverage differs from YamlParse's).
    */
  private def referenceSection(ypSamples: Map[String, Sample], documents: Seq[(String, String)]): Unit =
    println("== extra reference parsers (parse stage; ratio < 1 means YamlParse is faster; n/a = unsupported) ==")
    println(
      fmt("%-42s %9s", "benchmark", "bytes") +
        referenceParsers.map(p => fmt(" %11s %8s", p.name, p.ratioLabel)).mkString
    )
    val ratios = referenceParsers.map(p => p.ratioLabel -> mutable.ArrayBuffer.empty[Double]).toMap
    documents.foreach:
      case (label, input) =>
        val yp = ypSamples(label)
        val cells = referenceParsers.map: p =>
          tryReference(p, input) match
            case Some(_) =>
              val sample = measureOne(p.parse(input))
              val ratio = yp.medianNs / sample.medianNs
              ratios(p.ratioLabel) += ratio
              fmt(" %11s %8.2f", time(sample.medianNs), Double.box(ratio))
            case None => fmt(" %11s %8s", "n/a", "")
        println(fmt("%-42s %9d", label, Int.box(input.length)) + cells.mkString)
    referenceParsers.foreach: p =>
      val rs = ratios(p.ratioLabel)
      if rs.nonEmpty then
        val geomean = math.exp(rs.map(r => math.log(r)).sum / rs.size)
        println(
          fmt(
            "geomean %s = %.2f over %d/%d docs (informational, not gated)",
            p.ratioLabel,
            Double.box(geomean),
            Int.box(rs.size),
            Int.box(documents.size)
          )
        )
    println()

  /** Allocation comparison with the extra reference parsers (parse stage only). */
  private def referenceAllocationSection(documents: Seq[(String, String)]): Unit =
    println("== allocations, extra reference parsers (parse stage; YP/lib, < 1 means YamlParse allocates less) ==")
    println(
      fmt("%-42s", "benchmark") +
        referenceParsers.map(p => fmt(" %11s %8s", p.name, p.ratioLabel)).mkString
    )
    documents.foreach:
      case (label, input) =>
        val (ypBytes, _) = allocatedBytes(YamlParser.parseNodes(input), 100)
        val cells = referenceParsers.map: p =>
          tryReference(p, input) match
            case Some(_) =>
              val (otherBytes, _) = allocatedBytes(p.parse(input), 100)
              fmt(" %11s %8.2f", bytes(otherBytes), Double.box(ypBytes / otherBytes))
            case None => fmt(" %11s %8s", "n/a", "")
        println(fmt("%-42s", label) + cells.mkString)
    println()

  /** Coverage and timing of the extra reference parsers on the yaml-test-suite corpus, over each parser's supported
    * subset.
    */
  private def referenceSuiteSection(): Unit =
    val suite = suiteInputs
    if suite.nonEmpty then
      println("== extra reference parsers on yaml-test-suite ==")
      referenceParsers.foreach: p =>
        val supported = suite.filter(in => tryReference(p, in).isDefined)
        val coverage = fmt("%s: %d/%d documents parsed", p.name, Int.box(supported.size), Int.box(suite.size))
        if supported.isEmpty then println(coverage)
        else
          val yp = measureOne(supported.foreach(in => YamlParser.parseNodes(in)))
          val other = measureOne(supported.foreach(in => tryReference(p, in)))
          println(
            coverage + fmt(" - %s, ratio %.2f", time(other.medianNs), Double.box(yp.medianNs / other.medianNs))
          )
      println()

  private def breakdownSection(documents: Seq[(String, String)]): Unit =
    println("== YamlParse stage breakdown (median) ==")
    println(fmt("%-42s %9s %11s %13s %11s", "benchmark", "bytes", "parseNodes", "compose-only", "full parse"))
    val schema = new YamlTypesSchema
    documents.foreach:
      case (label, input) =>
        val docs = YamlParser.parseNodes(input) match
          case Right(d) => d
          case Left(e)  => throw new IllegalStateException(s"$label does not parse: $e")
        val parseNodesTime = measureOne(YamlParser.parseNodes(input))
        val composeTime = measureOne(Composer.composeAll(docs, schema))
        val fullTime = measureOne(YamlParser.parse(input))
        println(
          fmt(
            "%-42s %9d %11s %13s %11s",
            label,
            Int.box(input.length),
            time(parseNodesTime.medianNs),
            time(composeTime.medianNs),
            time(fullTime.medianNs)
          )
        )
    println()

  private def scalingProbe(): Unit =
    println("== Scaling probe: fixed cost vs per-key cost (full parse) ==")
    val sizes = Seq(0, 10, 100, 1000)
    val points = sizes.map: n =>
      val input = (0 until n).map(i => s"key$i: value $i\n").mkString
      (n.toDouble, measureOne(YamlParser.parse(input)).medianNs)
    points.foreach { case (n, ns) => println(fmt("keys=%5.0f  %s", Double.box(n), time(ns))) }
    val m = points.size.toDouble
    val sumX = points.map(_._1).sum
    val sumY = points.map(_._2).sum
    val sumXY = points.map(p => p._1 * p._2).sum
    val sumXX = points.map(p => p._1 * p._1).sum
    val slope = (m * sumXY - sumX * sumY) / (m * sumXX - sumX * sumX)
    val intercept = (sumY - slope * sumX) / m
    println(fmt("=> fixed cost ~ %s, per-key cost ~ %.0fns", time(intercept), Double.box(slope)))
    println()

  private def allocationSection(snake: Yaml, documents: Seq[(String, String)]): Unit =
    println("== allocations and GC pauses (JFR allocation samples, per op) ==")
    println(fmt("%-46s %11s %11s %8s %10s %10s", "benchmark", "YamlParse", "SnakeYAML", "YP/SY", "YP gc", "SY gc"))
    documents.foreach:
      case (label, input) =>
        val (ypParse, ypParseGc) = allocatedBytes(YamlParser.parseNodes(input), 100)
        val (syParse, syParseGc) = allocatedBytes(snake.composeAll(new StringReader(input)).asScala.size, 100)
        println(
          fmt(
            "%-46s %11s %11s %8.2f %10s %10s",
            s"$label / parse",
            bytes(ypParse),
            bytes(syParse),
            Double.box(ypParse / syParse),
            time(ypParseGc),
            time(syParseGc)
          )
        )
        val (ypLoad, ypLoadGc) = allocatedBytes(YamlParser.parse(input), 100)
        val (syLoad, syLoadGc) = allocatedBytes(snake.loadAll(new StringReader(input)).asScala.size, 100)
        println(
          fmt(
            "%-46s %11s %11s %8.2f %10s %10s",
            s"$label / load",
            bytes(ypLoad),
            bytes(syLoad),
            Double.box(ypLoad / syLoad),
            time(ypLoadGc),
            time(syLoadGc)
          )
        )
    println()

  /** Per-document parse time for the valid and error-marked suite documents, with absolute budgets: 1ms per document,
    * and the error total at most 1.2x the valid total (failure paths must stay within the same order of cost).
    */
  private def budgetSection(): Unit =
    val valid = suiteInputs
    val errors = suiteDocuments(expectError = true)
    if valid.nonEmpty || errors.nonEmpty then
      // Steady-state warmup: absolute totals are meaningless before the JIT
      // settles (they can be several times the warm value).
      {
        val all = valid ++ errors
        val deadline = System.nanoTime() + 3_000_000_000L
        while System.nanoTime() < deadline do all.foreach(YamlParser.parseNodes(_))
      }
      val perDocumentBudget = 1_000_000L

      def timings(documents: Vector[String]): Vector[(Long, String)] =
        documents.map: in =>
          var best = Long.MaxValue
          var i = 0
          while i < 20 do
            val t0 = System.nanoTime()
            YamlParser.parseNodes(in)
            best = math.min(best, System.nanoTime() - t0)
            i += 1
          (best, in)

      def report(name: String, ts: Vector[(Long, String)], worst: Int): Long =
        val total = ts.map(_._1).sum
        println(s"== $name (parseNodes, best of 20) ==")
        ts.sortBy(-_._1)
          .take(worst)
          .foreach:
            case (ns, in) =>
              val firstLine = in.linesIterator.nextOption().getOrElse("").take(44)
              println(
                fmt("%10s %-5s %s", time(ns.toDouble), if ns > perDocumentBudget then "OVER" else "ok", firstLine)
              )
        println(
          fmt(
            "total %s over %d docs; per-doc budget %s -> %s",
            time(total.toDouble),
            Int.box(ts.size),
            time(perDocumentBudget.toDouble),
            if ts.forall(_._1 <= perDocumentBudget) then "ok" else "OVER"
          )
        )
        println()
        total

      val validTotal = report("valid documents", timings(valid), 8)
      val errorTotal = report("error inputs", timings(errors), 5)
      println(
        fmt(
          "error/valid total = %.2fx (max 1.2x) -> %s",
          Double.box(errorTotal.toDouble / validTotal),
          if errorTotal <= 1.2 * validTotal then "ok" else "OVER"
        )
      )
      println()

  private def suiteSection(snake: Yaml): Unit =
    val suite = suiteInputs
    if suite.nonEmpty then
      def snakeOk(op: String => Unit)(in: String): Boolean =
        try
          op(in); true
        catch case _: Exception => false

      val parseCommon = suite.filter(in =>
        YamlParser.parseNodes(in).isRight && snakeOk(in => snake.composeAll(new StringReader(in)).asScala.size)(in)
      )
      val loadCommon = suite.filter(in =>
        YamlParser.parse(in).isRight && snakeOk(in => snake.loadAll(new StringReader(in)).asScala.size)(in)
      )
      println(s"== yaml-test-suite corpus (${suite.size} non-error documents) ==")
      header()
      val (ypParse, syParse) = compare(
        parseCommon.foreach(in => YamlParser.parseNodes(in)),
        parseCommon.foreach(in => snake.composeAll(new StringReader(in)).asScala.size)
      )
      row(s"suite parse/compose (${parseCommon.size} docs)", parseCommon.map(_.length).sum, ypParse, syParse)
      val (ypLoad, syLoad) = compare(
        loadCommon.foreach(in => YamlParser.parse(in)),
        loadCommon.foreach(in => snake.loadAll(new StringReader(in)).asScala.size)
      )
      row(s"suite load (${loadCommon.size} docs)", loadCommon.map(_.length).sum, ypLoad, syLoad)
      val parseBytes = parseCommon.map(_.length).sum
      val loadBytes = loadCommon.map(_.length).sum
      println("suite ratios:")
      targetSummary(
        Seq(
          (s"suite parse/compose (${parseCommon.size} docs)", parseBytes, ypParse.medianNs / syParse.medianNs),
          (s"suite load (${loadCommon.size} docs)", loadBytes, ypLoad.medianNs / syLoad.medianNs)
        )
      )

  /** Real-world corpus comparison, one row per class (and a total): informational (no ratio target), since the corpus
    * is a sample of GitHub files and not a curated adversarial set.
    */
  private def corpusSection(snake: Yaml): Unit =
    val corpus = corpusDocuments
    if corpus.nonEmpty then
      def ok(op: String => Any)(in: String): Boolean =
        try
          op(in); true
        catch case _: Exception => false

      val byClass = corpus.groupBy(_._1).view.mapValues(_.map(_._2)).toSeq.sortBy(-_._2.size)
      println(s"== real-world corpus (${corpus.size} documents) ==")
      println("corpus by class: " + byClass.map((name, docs) => s"$name=${docs.size}").mkString(" "))
      header()

      val rows = mutable.ArrayBuffer.empty[(String, Double)]
      def stage(
          kind: String,
          name: String,
          documents: Seq[String],
          ypOp: String => Any,
          syOp: String => Any,
          ypOk: String => Boolean
      ): Unit =
        val common = documents.filter(in => ypOk(in) && ok(syOp)(in))
        if common.nonEmpty then
          val (yp, sy) = compare(common.foreach(ypOp), common.foreach(syOp))
          val label = s"corpus $name [$kind] (${common.size} docs)"
          row(label, common.map(_.length).sum, yp, sy)
          rows += label -> (yp.medianNs / sy.medianNs)

      def stages(kind: String, documents: Seq[String]): Unit =
        stage(
          kind,
          "parse",
          documents,
          in => YamlParser.parseNodes(in),
          in => snake.composeAll(new StringReader(in)).asScala.size,
          in => YamlParser.parseNodes(in).isRight
        )
        stage(
          kind,
          "load",
          documents,
          in => YamlParser.parse(in),
          in => snake.loadAll(new StringReader(in)).asScala.size,
          in => YamlParser.parse(in).isRight
        )

      byClass.foreach((kind, documents) => stages(kind, documents))
      stages("total", corpus.map(_._2))
      println("corpus ratios (informational, not gated):")
      rows.foreach { case (label, ratio) => println(fmt("%s %.2fx", label, Double.box(ratio))) }
      println()

  // ---- JSON fast-path experiment --------------------------------------------

  /** The suite's `in.json` payloads (case id, text), skipping empty files. */
  private def jsonInputs: Vector[(String, String)] =
    val root = Paths.get("src/test/resources/yaml-test-suite")
    if !Files.isDirectory(root) then Vector.empty
    else
      val stream = Files.walk(root)
      try
        stream
          .iterator()
          .asScala
          .filter(p => p.getFileName.toString == "in.json" && Files.size(p) > 0)
          .toVector
          .sortBy(_.toString)
          .map(p => p.getParent.getFileName.toString -> Files.readString(p))
      finally stream.close()

  /** Measures the JSON fast path against the full parser on the suite's `in.json` payloads (informational). */
  private def jsonFastSection(): Unit =
    val documents = jsonInputs
    if documents.nonEmpty then
      val accepted = documents.filter((_, text) => JsonFastParser.parse(text).isDefined)
      val mismatches = accepted.filter((_, text) => JsonFastParser.parse(text) != YamlParser.parse(text).toOption)
      println(s"== JSON fast path (${documents.size} in.json payloads) ==")
      println(s"accepted: ${accepted.size}/${documents.size}; mismatches vs the full parser: ${mismatches.size}")
      mismatches.take(5).foreach((id, _) => println(s"  mismatch: $id"))
      if accepted.nonEmpty then
        val texts = accepted.map(_._2)
        println(fmt("%-42s %9s %11s %11s %11s %7s", "benchmark", "bytes", "fast", "full", "fast min", "F/Y"))
        val (fast, full) = compare(
          texts.foreach(text => JsonFastParser.parse(text)),
          texts.foreach(text => YamlParser.parse(text))
        )
        println(
          fmt(
            "%-42s %9d %11s %11s %11s %7.2f",
            s"fast path (${texts.size} docs)",
            Int.box(texts.map(_.length).sum),
            time(fast.medianNs),
            time(full.medianNs),
            time(fast.minNs),
            Double.box(fast.medianNs / full.medianNs)
          )
        )
        println()

  // ---- main -----------------------------------------------------------------

  def main(args: Array[String]): Unit =
    val options = new org.yaml.snakeyaml.LoaderOptions()
    options.setNestingDepthLimit(1000)
    options.setCodePointLimit(Int.MaxValue)
    options.setMaxAliasesForCollections(100000)
    val snake = new Yaml(options)

    val configDocuments = Vector(
      "config: compose 10 services" -> composeDoc(10),
      "config: compose 100 services" -> composeDoc(100),
      "config: k8s 10 deployments" -> k8sDoc(10),
      "config: k8s 50 deployments" -> k8sDoc(50),
      "config: actions 10 jobs" -> actionsDoc(10),
      "config: actions 50 jobs" -> actionsDoc(50),
      "config: spring 50 sections" -> springDoc(50)
    )
    val syntheticDocuments = Vector(
      "large mapping (5k keys)" -> largeMapping(5000),
      "large sequence (5k items)" -> largeSequence(5000),
      "deep nesting (100 levels)" -> deepNesting(100),
      "long literal (2k lines)" -> longLiteral(2000),
      "flow heavy (2k nodes)" -> flowHeavy(2000)
    )

    val documents = configDocuments ++ syntheticDocuments
    // Cross-case JIT warmup: the first measured case would otherwise absorb
    // compilation of the whole parser stack and report inflated numbers.
    (0 until 5).foreach: _ =>
      documents.foreach:
        case (_, in) =>
          YamlParser.parseNodes(in)
          YamlParser.parse(in)
          snake.composeAll(new StringReader(in)).asScala.size
          snake.loadAll(new StringReader(in)).asScala.size
          referenceParsers.foreach(p => tryReference(p, in))

    val selection = args.headOption.getOrElse("all")
    if selection == "all" || selection == "parse" then
      val ypSamples = comparisonSection(
        snake,
        "== parse/compose stage (representation graph: parseNodes vs composeAll) ==",
        in => YamlParser.parseNodes(in),
        in => snake.composeAll(new StringReader(in)).asScala.size,
        documents
      )
      referenceSection(ypSamples, documents)
    if selection == "all" || selection == "load" then
      comparisonSection(
        snake,
        "== load stage (composition + construction: parse vs loadAll) ==",
        in => YamlParser.parse(in),
        in => snake.loadAll(new StringReader(in)).asScala.size,
        documents
      )
    if selection == "all" || selection == "alloc" then
      allocationSection(snake, configDocuments)
      referenceAllocationSection(configDocuments)
    if selection == "all" || selection == "breakdown" then breakdownSection(configDocuments)
    if selection == "all" || selection == "scaling" then scalingProbe()
    if selection == "all" || selection == "suite" then
      suiteSection(snake)
      referenceSuiteSection()
    if selection == "all" || selection == "real" then corpusSection(snake)
    if selection == "all" || selection == "jsonfast" then jsonFastSection()
    if selection == "all" || selection == "slow" || selection == "errors" || selection == "budgets" then budgetSection()

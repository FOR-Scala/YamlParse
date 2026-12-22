# YamlParse

> YAML 1.2.2 processor for Scala 3 with FastParse 3

## Scope

Implemented:

- **Grammar** (§5-§9 of [YAML 1.2.2](https://yaml.org/spec/1.2.2/)): streams,
  documents, block and flow styles, scalar styles, indentation, comments and
  directives.
- **Schemas** (§10): failsafe, JSON and Core schemas, plus the yaml.org type
  extensions (`binary`, `timestamp`, `set`, `omap`, `pairs`, merge keys) and
  a lenient extension accepting YAML 1.1-style `_` digit separators in
  explicitly tagged `!!int`/`!!float` numbers.
- **Representation model**: a metadata-rich node graph (tags, anchors,
  styles, aliases, source marks, document markers, opt-in comments) next to
  the constructed `YamlNode` AST.
- **Event stream** (§3.1 serialization events, yaml-test-suite format).
- **Emitter**: event-faithful presentation of the representation model,
  re-emitting preserved comments on request.
- **JSON output**: `Yaml.toJson`/`dumpJson` present the constructed AST as
  JSON (double-quoted strings, flow collections only, configurable
  indentation or compact).
- **JSON fast path**: `YamlParser.parseFast` tries a strict-JSON scanner
  before the full grammar and falls back to the general parser otherwise
  (a conservative optimization, not a JSON-only mode).
- **Format type classes**: reader/writer/format, basic and collection
  formats, `Mirror`-based product/tuple/sum derivation, field defaults
  (explicit `DefaultValue`, then case class parameter defaults, then the
  field format), configurable field naming (including
  `FieldNaming.Custom`), per-field key aliases, null policy, strict
  unknown-key checks with suggestions, and lenient scalar coercion
  (`ScalarPolicy`).
- **Facade**: `Yaml.loadAll/loadOne/loadNodes/parse/parseBytes/construct/load/loadOrThrow/presentNodes/dump/dumpNode/toJson/dumpJson`
  (`load` accepts `String`, `Seq[Char]`, `Array[Byte]`, `InputStream` and
  `Reader`; `loadOrThrow` throws `YamlException`; `dump` writes a value and
  presents it).

Out of scope (declined): streaming/incremental input. String and byte APIs
materialize the input before parsing; the limitation is documented on
`YamlParser`.

## Toolchain

| Component | Version |
|---|---:|
| Scala | 3.10.1 |
| FastParse | 3.1.1 |
| sbt | 2.1.4 |
| munit | 1.3.6 |
| Scala.js _(JavaScript build)_ | 1.22.0 |
| Scala Native _(Native build)_ | 0.5.12 |
| SnakeYAML _(test-only reference parser)_ | 2.7 |
| scala-yaml (VirtusLab) _(test-only reference parser)_ | 0.3.3 |
| kaitai-yaml _(test-only reference parser)_ | 0.1 |

## Parser design

- **FastParse 3 idioms**: rules are plain `def`s taking `(using P[Any])`;
  `NoWhitespace` because the YAML grammar handles whitespace explicitly;
  dynamic state changes through `flatMapX`; custom parsers are plain
  functions over the `ParsingRun`.
- **Context**: `Ctx(indent, style, chomp)` is the spec's `(n, c)` parameters
  plus block-scalar chomping; a mutable `Session` holds the tag context and
  the current `%YAML` version, reset per document.
- **No lookbehind**: plain scalars are split into word/attached-character
  rules; the only positional check is a line-start test (previous character
  is a break), used just to gate comment lines and entries after a break.
- **Hand-written scanners** for the hot character-level rules, each a local
  equivalence validated by a differential test against the plain combinator
  rule: plain one-line scalars, plain continuation lines,
  double-quoted content, single-quoted content, double-quoted keys, block
  scalar content (`nbCharRun`), comment text and white-space runs
  (`sWhiteRun`, returning length + tab flag).
- **Exact fast paths**: where the grammar makes the outcome decidable from
  the leading characters, hot rules short-circuit instead of running the
  full alternative machinery - `s-separate-lines`, `l-comment`, the
  indentation scan of a next-line node, and the plain-scalar continuation
  check (a continuation line must start with a break).
- **Flow collections**: iterative entry builders (the grammar is
  right-recursive) and sequence-entry unification (the node is parsed once,
  then an optional pair value decided by a `:` lookahead).
- **First-character dispatch** at choice points whose start sets are
  provably disjoint (`ns-flow-content`, `c-flow-json-content`,
  `ns-flow-node`, `ns-flow-yaml-node`, map/pair entries, and the block-node
  dispatch in `sl-node-at`); ambiguous starts keep the plain alternative
  order.

## Representation model and schemas

- `graph.Node` keeps what the constructed AST discards: `ScalarNode`,
  `SequenceNode`, `MappingNode`, `AliasNode`, styles, tag properties,
  anchor names, and `Document(explicitStart, explicitEnd, hasDirectives)`.
- `Composer` resolves anchors to shared nodes, rejects unidentified aliases
  (§7.1), and represents cycles either as `YamlAlias` partial
  representations or through mutable mapping placeholders.
- `YamlSchema` follows §10: exact-string dispatch for `!!null`/`!!bool`, a
  hand-written numeric classifier instead of regexes (the timestamp
  patterns are compiled once), duplicate-key policy configurable (§3.2.1.1;
  default last-wins to match the suite), merge-key expansion, and the
  1024-character implicit-key limit.

## Errors

All public entry points return `Either[YamlError, ...]`. Parse failures
carry the exact 1-based line/column (§3.1.3 problem mark) and a caret
excerpt of the offending line. Construction failures from `Yaml.load` carry
the field path and, when the parser captured it, the source mark of the
failing node; schema/composition errors are wrapped at the boundary without
a mark.

## Layout

```
build.sbt                          dependencies, scalacOptions (-Wconf for ArrowAssoc)
project/build.properties           sbt.version=2.1.4
shared/src/main/scala/cua/li/ti/yaml/
  Yaml.scala                       load/present facade
  YamlError.scala                  structured error with a §3.1.3 problem mark and field path
  YamlException.scala              the exception thrown by loadOrThrow
  YamlParse.scala                  AST/graph diff and round-trip assertions (test/debug helpers)
  FormatOptions.scala              parse/present options (comments, line width, indent, style policy)
  graph/                           representation graph (§3.2.2, §7, §8, §9.1)
    Node.scala                     Node, ScalarNode, SequenceNode, MappingNode, AliasNode, Mark
    Styles.scala                   ScalarStyle / CollectionStyle, StyleHint and StyleDefaults
    Comment.scala                  Comment / NodeComments (§6.6)
    Document.scala                 Document with marker information
  model/                           constructed AST (§3.2.2 after construction, §10)
    YamlNode.scala                 sealed YamlNode hierarchy (+ YamlMapNode)
    YamlTag.scala                  tag property model (§6.9.1)
    YamlDirective.scala            %-directive model (§6.8)
    aliases.scala                  shared type aliases
  compose/Composer.scala           alias/anchor resolution and construction (§3.2.2, §10)
  schema/
    YamlSchema.scala               failsafe/JSON/Core/yaml.org schemas (§10)
    YamlTagContext.scala           %TAG handle table (§6.8.2)
    Numbers.scala                  numeric scalar classification (§10.2/§10.3)
  format/                          format type classes, syntax and derivation (§10)
    YamlFormat.scala               YamlReader / YamlWriter / YamlFormat
    FormatSyntax.scala             `value.toYaml` / `node.as[A]` extensions
    DeserializationException.scala read-failure type and helper
    BasicFormats.scala             primitive formats + ScalarPolicy
    CollectionFormats.scala        collection formats
    LiftFormats.scala              lifting helpers
    DefaultValue.scala             defaults for fields missing from a mapping
    DerivationConfig.scala         field naming, aliases, null policy and strict unknown-key policy
    YamlDerivation.scala           Mirror-based product/tuple/sum derivation
    DefaultYamlProtocol.scala      all formats in one protocol
  event/Event.scala                §3.1 event rendering
  emit/NodeEmitter.scala           style-preserving emitter (§7, §8, §9)
  emit/JsonEmitter.scala           JSON presentation of the constructed AST
  parser/
    Markers.scala                  Style / Chomp state enums
    Context.scala                  Ctx (n, c, chomp) + Session (options, tags, version)
    Characters.scala               §5
    Structures.scala               §6
    FlowStyles.scala               §7
    BlockStyles.scala              §8
    Streams.scala                  §9
    YamlParser.scala               entry point
    JsonFastParser.scala           strict-JSON fast path (falls back to the grammar)
shared/src/test/scala/...         unit tests and differential oracles (all platforms)
jvm/src/test/scala/...            JVM-only tests: yaml-test-suite conformance, benchmark
jvm/src/main/scala/...            JVM-only sources: format/MirrorDefaults.scala via java.lang.reflect
js/src/main/scala/...             Scala.js-only sources: format/MirrorDefaults.scala without reflection
native/src/main/scala/...         Scala Native-only sources: format/MirrorDefaults.scala without reflection
src/test/resources/yaml-test-suite/ suite data (not committed; see below)
```

_Package conventions:_ `graph` is the representation graph produced by the
parser (presentation metadata), `model` is the constructed AST, and `format`
holds the type classes, syntax and derivation. The codebase uses Scala 3
idioms throughout: `given`/`using` for type-class resolution and `extension`
methods for syntax.

## Conformance and tests

The vendored yaml-test-suite is the correctness oracle. For each case:

- `error` cases must be rejected;
- others must parse, produce the exact `test.event` stream, match `in.json`
  when present (BigDecimal-exact), round-trip `out.yaml`/`emit.yaml` to the
  same AST, and the emitted stream (`parseNodes` → `NodeEmitter` → events)
  must reproduce the same event stream and composed AST.

Current state: **402 / 402 suite cases pass**; **14 suites, 636 tests on
the JVM** (the same suites, minus the JVM-only ones, also run on Scala.js
and Scala Native):

Run `sbt yamlparseJVM/test` for the JVM, `sbt yamlparseJS/test` for
Scala.js (needs Node.js) and `sbt yamlparseNative/test` for Scala Native
(needs clang); `sbt test` runs all three.
| Suite | Tests |
|---|---:|
| YamlTestSuiteConformance | 402 |
| YamlParserSuite (grammar, bytes/encoding and error marks) | 55 |
| DerivationSuite | 29 |
| YamlSemanticsSuite | 28 |
| RepresentationGraphSuite (parse nodes + comment round-trip) | 28 |
| NodeEmitterSuite (emitter, line width, indent, hints, style policy) | 22 |
| FormatSuite (formats, combinators, scalar policy) | 22 |
| YamlParseSuite (AST and graph diff, round-trip assertions) | 13 |
| JsonEmitterSuite (JSON output) | 12 |
| JsonFastSuite (JSON fast path) | 8 |
| DifferentialSuite (double/single-quoted, leaf scanners, flow entry) | 5 |
| YamlFacadeSuite (dump, byte/stream/reader loads) | 5 |
| ExternalDerivationSuite (outside the library package) | 4 |
| SchemaDispatchSuite (exact-string vs regex oracle) | 3 |

Differential oracles keep straightforward combinator rules in test code and
compare success/failure and produced values over boundary-character corpora
(fixed cases, exhaustive short combinations, seeded random strings).

### Downloading the test resources

The yaml-test-suite corpus is **not committed** (`yaml-test-suite/` is
git-ignored). Fetch the `data` branch of the official repository and vendor
it under `src/test/resources/yaml-test-suite`:

```bash
git clone --depth 1 --branch data https://github.com/yaml/yaml-test-suite /tmp/yaml-test-suite
mkdir -p src/test/resources/yaml-test-suite
cp -r /tmp/yaml-test-suite/. src/test/resources/yaml-test-suite/
```

Each case is a directory named after its test id, holding `in.yaml`,
`test.event` and, when available, `in.json`, `out.yaml`, `emit.yaml` or an
`error` marker. Without the corpus, `YamlTestSuiteConformance` finds no cases
(it does not fail), and the rest of the build is unaffected.

## Performance

Reference comparison against **SnakeYAML 2.7** on the same JVM (Temurin
JDK 26.0.2). The benchmark is a test-source main, deliberately excluded from
`sbt test` (timing assertions would be flaky); it lives in
`src/test/scala/cua/li/ti/yaml/bench/Benchmark.scala` and is run with:

```
sbt "yamlparseJVM/Test/runMain cua.li.ti.yaml.bench.Benchmark"          # all sections
sbt "yamlparseJVM/Test/runMain cua.li.ti.yaml.bench.Benchmark load"     # one section
```

_Reference parser:_ SnakeYAML is the gated reference on JVM.

_Comparison target:_ **YamlParse/SnakeYAML ≤ 1 in every section
where a comparison is possible** (parse, load, alloc, suite),
and a geomean ≤ 1 per section. Sections `breakdown` and `scaling` are exempt
since they have no SnakeYAML stage equivalent.

_Budget target:_ per document **≤ 1ms** for both valid and error-marked inputs;
totals are the sum of **best-of-20** per-document timings, and the error total
must be at most **1.2×** the valid total (after a 3s steady-state warmup,
since absolute totals are otherwise dominated by JIT state).

_Sections:_ `parse` (parseNodes vs composeAll), `load` (parse vs loadAll),
`alloc` (JFR allocation samples + GC pauses, both stages), `breakdown`
(parseNodes / compose-only / full parse), `scaling` (fixed vs per-key cost),
`suite` (yaml-test-suite corpus), `real` (embedded real-world corpus, see
below), `jsonfast` (JSON fast path on the suite's `in.json`), `budgets`
(per-document budgets for valid and error inputs, aliases `slow`/`errors`).
Protocol: steady-state
calibration, batched samples (≥30ms), ABBA interleaving, median of 10
samples. Ratios are indicative (hand-rolled harness, no JMH, one JVM run
≈ ±30% on small documents).

_Document corpus:_ mix of generated config templates and synthetic
stress documents; scalar contents are generated with a fixed seed, so every
run measures exactly the same inputs.
The `real` section reads `src/test/resources/real-corpus/`,
collected by `bench/collect_corpus.py`: 1,922 embedded
(so the benchmark stays offline) GitHub documents, obtained through
GitHub code search sliced per path/extension,
permissive-license allowlist, most recently pushed repositories first,
deduplicated by content hash, with provenance in `real-corpus/MANIFEST.md`.
The ratios for `real` section are informational as it represents
a sample of GitHub from 2013 to 2026, not a curated adversarial set.

_Additional two parsers:_ written in Scala but
since their coverage differs from YamlParse's,
unsupported documents are shown as `n/a` and excluded,
and no ratio target is enforced;
the suite section prints each parser's coverage.
They are reported for information only:
  - **VirtusLab scala-yaml** - _Scala Yaml is a dependency-free Scala library that allows you to work with YAML_
  - **Kaitai YAML** - _A lightweight YAML parser for Scala that handles a practical subset of YAML 1.2_

_Numbers below_ are the median of 5 runs on the `0.6.0` working tree.
The harness is noisy (±30% on small documents), so
single-run values are indicative only.

Median of 5 runs (YP/SY ratio, < 1 means YamlParse is faster):

| Case | Bytes | parse stage | load stage |
|---|---:|---:|---:|
| config: compose 10 services | 4,447 | 0.81× | 0.78× |
| config: compose 100 services | 43,179 | 0.82× | 0.89× |
| config: k8s 10 deployments | 7,223 | 0.94× | 0.81× |
| config: k8s 50 deployments | 36,099 | 0.67× | 0.65× |
| config: actions 10 jobs | 5,281 | 0.64× | 0.67× |
| config: actions 50 jobs | 26,400 | 0.63× | 0.72× |
| config: spring 50 sections | 13,526 | 1.09× | 1.03× |
| large mapping (5k keys) | 110,401 | 0.66× | 0.69× |
| large sequence (5k items) | 45,582 | 0.55× | 0.61× |
| deep nesting (100 levels) | 10,595 | 0.42× | 0.48× |
| long literal (2k lines) | 150,008 | 0.53× | 0.52× |
| flow heavy (2k nodes) | 48,891 | 0.52× | 0.58× |
| yaml-test-suite (common docs) | 14,063 | 9.62× | 1.12× |

Real-world corpus (median of 5 runs, informational - not gated):

| Class | Docs | parse stage | load stage |
|---|---:|---:|---:|
| other | 564 | 0.86× | 0.83× |
| k8s | 433 | 0.86× | 0.79× |
| config | 390 | 0.80× | 0.75× |
| workflows | 270 | 0.86× | 0.82× |
| compose | 256 | 0.85× | 0.83× |
| total | 1,913 | 0.81× | 0.77× |

_Allocations:_ through JFR `ObjectAllocationSample`, 0.43-0.77× of SnakeYAML
on the measured stages - YamlParse allocates less,
so the remaining CPU gap is parser/combinator work, not GC pressure.

_Extra reference parsers_ (median of 5 runs, informational - not gated: their
YAML coverage differs from YamlParse's, so unsupported documents are
excluded):

| Parser | parse docs | parse geomean YP/lib | alloc YP/lib | suite docs | suite YP/lib |
|---|---:|---:|---:|---:|---:|
| scala-yaml 0.3.3 | 12/12 | 0.72 | 0.63-0.80× | 254/308 | 1.98 |
| Kaitai YAML 0.1 | 8/12 | 0.51 | 0.73-0.91× | 192/308 | 0.24 |

`YP/lib < 1` means YamlParse is faster; the suite ratio is measured over each
parser's own supported subset and is highly variable run to run, so it is not
comparable across rows.

### Targets and status

| Target | Status |
|---|---|
| ≤1× vs SnakeYAML where comparable (parse/load/alloc), geomean ≤1 | met on 5-run medians: parse geomean 0.66, load geomean 0.70, alloc 0.43-0.77×; two cases are slightly over 1× (spring 50 sections: 1.09× parse, 1.03× load) |
| Conformance Suite vs SnakeYAML ≤1× | **not met** (9.62× parse, 1.12× load; suite geomean 3.18) - adversarial class, the load ratio is noise-dominated |
| Budgets: per-doc ≤1ms (valid and error), best-of-20 totals, error ≤1.2× valid | 5-run medians: per-document budgets met (308 valid docs 2.49ms, 94 error docs 2.63ms); error/valid 1.15× (runs 1.04-1.60×, limit 1.2×) |
| Sections without a SnakeYAML equivalent (breakdown, scaling) | exempt |

The per-key cost is ~1269ns (the linear fit's fixed cost is noise: -1.6µs to 20.9µs across runs).

## Known limitations

- **Streaming input is declined**: string and byte APIs materialize the whole
  stream before parsing; there is no incremental parser.
  Streaming was considered but deferred in favor of stabilizing the materialization API.
- **Comment round-trip is opt-in and partial**: enabled with
  `FormatOptions.preserveComments`, it keeps only the comments whose
  attachment point the representation graph can express (document-level
  comments, leading comments of block collection entries, and inline or
  trailing comments of entry values and sequence items; a leading comment of
  a mapping value is emitted on its own line). Comments inside flow
  collections and comments after block-scalar headers are dropped.
- **Cyclic references are only partially represented**: the immutable AST
  keeps an unresolved `YamlAlias` (or a mutable mapping placeholder) instead
  of a true cyclic graph.
- **Derivation is intentionally simple**: sum types use nested mode only
  (`{Alternative: body}`, singleton alternatives as bare names) and field
  names are transformed as a whole through `FieldNaming`. Field defaults are
  resolved as an explicit `DefaultValue`, then the case class parameter
  default (read from the companion's default getters on the JVM), then the
  field format applied to `null`. Aliases are configured through
  `DerivationConfig` (`withAliases`), not through an annotation: Scala
  annotations do not survive to the classfile without a macro.
- **No case class parameter defaults on Scala.js or Scala Native**: there is
  no `java.lang.reflect` on those platforms, so derivation falls back to an
  explicit `DefaultValue` or to the field format (`Option` fields default to
  `None`).
- **UTF-32 detection where the charset is missing**: `detectEncoding`
  reports UTF-8 for UTF-32 streams on platforms without the UTF-32 charset
  (Scala.js). `parseBytes` decodes UTF-32 itself, so parsing is unaffected.
- **Style hints are emitter-side**: `StyleHint` and `StyleDefaults` refine
  how a graph node is presented (`lineWidth` wrapping, ambiguous-string
  quoting, flow thresholds). `quoteAmbiguous` only applies to scalars marked
  `PreferPlain`, because the representation graph does not know the
  constructed type of a plain scalar.
- **Recursive derivation needs `lazyFormat`**: `Mirror`-based derivation does
  not break the implicit recursion of self-referential case classes on its
  own.
- **Composition and schema errors carry no source mark**: problems found while
  building the representation graph (unidentified aliases, duplicate keys,
  invalid tags) are reported without line/column. Construction failures from
  `Yaml.load` keep the field path and the source mark of the failing node when
  the parser captured one; `Yaml.construct` on an AST alone has no source
  text, so it stays mark-less.
- **Source marks are always captured**: the parser records a `Mark` for every
  node and `Yaml.load` uses it to place construction errors; there is no
  option to disable it, so every parsed graph carries the extra field (and the
  node copy that attaches it).
- **Source marks are part of graph node equality**: parsed nodes carry a
  `Mark`, so structural comparisons should use `Node.stripMarks` /
  `Document.stripMarks`.
- **`Yaml.dump` is a partial inverse**: it presents the constructed AST with
  the yaml.org tags it knows (binary, set, pairs, omap), but anchors are not
  reconstructed (`YamlAlias` becomes an alias without an anchor) and custom
  tags are lost.
- **The yaml-test-suite parse ratio is high**: adversarial edge cases with
  exponential-ish backtracking and high run-to-run variance; the absolute
  per-document budgets are met, but the `<= 1x` comparison target is not.
- **Benchmark caveats**: a single-JVM hand-rolled harness (no JMH); ratios
  for small documents are noisy (±30% run to run), so single-run gates on
  them are indicative only.
- **The JSON fast path is conservative**: only collection roots (`{`/`[`)
  written in strict JSON are fast-pathed (no tabs in whitespace, comments,
  trailing commas, single quotes or duplicate keys); everything else goes
  through the full parser. It speeds up JSON-shaped files (~17× on the
  suite's `in.json` corpus, with the same AST as the full parser) but stays
  well behind a dedicated JSON parser.

## Milestones

1. **Toolchain**: sbt 2.1.4, Scala 3.10.1, FastParse 3.1.1, munit 1.3.6.
2. **Format layer**: `YamlReader`/`YamlWriter`/`YamlFormat` type classes,
   basic and collection formats, and `Mirror`-based derivation.
3. **Grammar**: `Characters`/`Structures`/`FlowStyles`/`BlockStyles`/`Streams`
   on FastParse 3, completing AST construction.
4. **Tests**: unit tests for scalars, collections, documents, anchors and
   tags; yaml-test-suite vendored with the accept/reject baseline, then event
   streams, `in.json` payloads and `out.yaml`/`emit.yaml` AST checks
   (402/402 cases).
5. **Representation layer**: graph model, `Composer`, schemas, events, byte
   encodings, structured `YamlError`, `NodeEmitter`, residual spec tests.
6. **Performance**: measurement harness and JFR profiling; schema/composer
   fast paths; hand-written scanners with differential oracles; flow
   restructuring/unification; first-character dispatch.
7. **API shape**: `given`/`using` type classes, `model`/`graph` packages,
   `YamlWriter` naming, extension syntax and the brace-less style.
8. **Comment round-trip**: opt-in `FormatOptions.preserveComments` on the
   representation graph and the emitter, with round-trip tests.
9. **User-defined classes**: `DefaultValue` and case class parameter
   defaults, `DerivationConfig` (field naming, aliases, null policy, strict
   unknown keys), nested sum-type derivation, field paths in errors and
   `Yaml.load[A](String)`.
10. **Writing conveniences**: `FormatOptions.lineWidth`, per-node
    `StyleHint`s, aggregate `StyleDefaults`, `Yaml.loadOrThrow`, and the
    `YamlParse.diff`/`assertRoundTrip` test helpers.
11. **Release hardening**: derivation tested from outside the library package,
    graph-level `diffGraph`/`assertRoundTripGraph`, `ScalarPolicy`, public
    `FieldPath`/`DeserializationFailure` helpers, source marks on
    construction errors, configurable `indent`, `Yaml.dump` and
    byte/stream/reader loads, `FieldNaming.Custom`, and unknown-key
    suggestions.
12. **Cross-platform**: JVM, Scala.js and Scala Native builds
    (`shared`/`jvm`/`js`/`native` layout), platform-specific mirror defaults
    (no reflection outside the JVM) and portable UTF-32 decoding, validated
    on a real-world corpus in the Benchmark.

## Install

Published to GitHub Packages (`for-scala/YamlParse`). GitHub Packages requires
an authenticated resolver (a GitHub token with `read:packages`), even for
public packages.

```scala
// build.sbt
resolvers += "GitHub Package Registry" at "https://maven.pkg.github.com/for-scala/YamlParse"
credentials += Credentials(
  "GitHub Package Registry",
  "maven.pkg.github.com",
  sys.env.getOrElse("GITHUB_ACTOR", "<github-user>"),
  sys.env.getOrElse("GITHUB_TOKEN", "<token-with-read:packages>")
)

libraryDependencies += "cua.li.ti" %% "yamlparse" % "0.6.0"
```

Both the JVM and the Scala.js artifacts are published (`yamlparse_3` and
`yamlparse_sjs1_3`), plus the Scala Native one (`yamlparse_native0.5_3`). In
sbt 2 `%%` resolves the platform artifact of the current project
automatically; in sbt 1.x use `%%%` (with `sbt-scalajs-crossproject` or
`sbt-scala-native-crossproject`) for a Scala.js or Scala Native project.

## License

[MIT](LICENSE) © 2026 Alain FAGOT BÉAREZ

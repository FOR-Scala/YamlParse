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
  styles, aliases, document markers, opt-in comments) next to the constructed
  `YamlNode` AST.
- **Event stream** (§3.1 serialization events, yaml-test-suite format).
- **Emitter**: event-faithful presentation of the representation model,
  re-emitting preserved comments on request.
- **Format type classes**: reader/writer/format, basic and collection
  formats, `Mirror`-based product/tuple/sum derivation, `DefaultValue` field
  defaults, configurable field naming and strict unknown-key checks.
- **Facade**: `Yaml.loadAll/loadOne/loadNodes/parse/construct/load/presentNodes`
  (including `Yaml.load[A](String)` parse+construct).

Out of scope (declined): streaming/incremental input. String and byte APIs
materialize the input before parsing; the limitation is documented on
`YamlParser`.

## Toolchain

| Component | Version |
|---|---:|
| Scala | 3.10.1 |
| sbt | 2.1.3 |
| FastParse | 3.1.1 |
| munit | 1.3.6 |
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
excerpt of the offending line; schema/composition errors are wrapped at the
boundary without a mark.

## Layout

```
build.sbt                          dependencies, scalacOptions (-Wconf for ArrowAssoc)
project/build.properties           sbt.version=2.1.3
src/main/scala/cua/li/ti/yaml/
  Yaml.scala                       load/present facade
  YamlError.scala                  structured error with a §3.1.3 problem mark
  FormatOptions.scala              parse/present options (comment preservation)
  graph/                           representation graph (§3.2.2, §7, §8, §9.1)
    Node.scala                     Node, ScalarNode, SequenceNode, MappingNode, AliasNode
    Styles.scala                   ScalarStyle / CollectionStyle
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
    BasicFormats.scala             primitive formats
    CollectionFormats.scala        collection formats
    LiftFormats.scala              lifting helpers
    DefaultValue.scala             defaults for fields missing from a mapping
    DerivationConfig.scala         field naming and strict unknown-key policy
    YamlDerivation.scala           Mirror-based product/tuple/sum derivation
    DefaultYamlProtocol.scala      all formats in one protocol
  event/Event.scala                §3.1 event rendering
  emit/NodeEmitter.scala           style-preserving emitter (§7, §8, §9)
  parser/
    Markers.scala                  Style / Chomp state enums
    Context.scala                  Ctx (n, c, chomp) + Session (options, tags, version)
    Characters.scala               §5
    Structures.scala               §6
    FlowStyles.scala               §7
    BlockStyles.scala              §8
    Streams.scala                  §9
    YamlParser.scala               entry point
src/test/scala/...                 unit tests, differential oracles, benchmark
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

Current state: **402 / 402 suite cases pass**; **15 suites, 544 tests**:

| Suite | Tests |
|---|---:|
| YamlTestSuiteConformance | 402 |
| YamlParserSuite | 35 |
| YamlSemanticsSuite | 28 |
| CommentRoundTripSuite | 18 |
| DerivationSuite | 12 |
| ResidualSpecSuite (§5-§9 holes) | 12 |
| FormatSuite | 9 |
| ParseNodesSuite | 9 |
| YamlErrorSuite | 8 |
| NodeEmitterSuite (curated + seeded random corpus) | 3 |
| SchemaDispatchSuite (exact-string vs regex oracle) | 3 |
| LeafScannerDifferentialSuite | 2 |
| DoubleQuotedDifferentialSuite | 1 |
| SingleQuotedDifferentialSuite | 1 |
| FlowSequenceEntryDifferentialSuite | 1 |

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
sbt "Test/runMain cua.li.ti.yaml.bench.Benchmark"          # all sections
sbt "Test/runMain cua.li.ti.yaml.bench.Benchmark load"     # one section
```

_Sections:_ `parse` (parseNodes vs composeAll), `load` (parse vs loadAll),
`alloc` (JFR allocation samples + GC pauses, both stages), `breakdown`
(parseNodes / compose-only / full parse), `scaling` (fixed vs per-key cost),
`suite` (yaml-test-suite corpus), `budgets` (per-document budgets for valid
and error inputs, aliases `slow`/`errors`). Protocol: steady-state
calibration, batched samples (≥30ms), ABBA interleaving, median of 10
samples. Ratios are indicative (hand-rolled harness, no JMH, one JVM run
≈ ±30% on small documents).

_Comparison target:_ **YP/SnakeYAML ≤ 1 in every section where a comparison is
possible** (parse, load, alloc, suite), and a geomean ≤ 1 per section.
`breakdown` and `scaling` have no SnakeYAML stage equivalent and are exempt.

_Reference parsers:_ SnakeYAML is the gated reference. Two more are reported
for information only (**VirtusLab scala-yaml** - a YAML 1.2 node parse - and
**Kaitai YAML** - a practical YAML 1.2 subset). Their coverage differs from
YamlParse's, so unsupported documents are shown as `n/a` and excluded, and no
ratio target is enforced; the suite section prints each parser's coverage.

_Budget target:_ per document **≤ 1ms** for both valid and error-marked inputs;
totals are the sum of **best-of-20** per-document timings, and the error total
must be at most **1.2×** the valid total (after a 3s steady-state warmup,
since absolute totals are otherwise dominated by JIT state).

Median of 5 runs (YP/SY ratio, < 1 means YamlParse is faster):

| Case | Bytes | parse stage | load stage |
|---|---:|---:|---:|
| config: compose 10 services | 4,122 | 0.75× | 0.60× |
| config: compose 100 services | 40,032 | 0.58× | 0.57× |
| config: k8s 10 deployments | 6,740 | 0.41× | 0.35× |
| config: k8s 50 deployments | 33,940 | 0.40× | 0.36× |
| config: actions 10 jobs | 4,965 | 0.49× | 0.49× |
| config: actions 50 jobs | 24,645 | 0.50× | 0.50× |
| config: spring 50 sections | 11,937 | 0.55× | 0.54× |
| large mapping (5k keys) | 97,780 | 0.45× | 0.43× |
| large sequence (5k items) | 58,890 | 0.64× | 0.58× |
| deep nesting (100 levels) | 10,595 | 0.39× | 0.39× |
| long literal (2k lines) | 150,008 | 0.76× | 0.72× |
| flow heavy (2k nodes) | 48,891 | 0.40× | 0.40× |
| yaml-test-suite (common docs) | 14,063 | 7.62× | 1.18× |

_Allocations:_ through JFR `ObjectAllocationSample`, 0.14-0.98× of SnakeYAML
on the measured stages - YamlParse allocates less,
so the remaining CPU gap is parser/combinator work, not GC pressure.

_Extra reference parsers_ (median of 5 runs, informational - not gated: their
YAML coverage differs from YamlParse's, so unsupported documents are
excluded):

| Parser | parse docs | parse geomean YP/lib | alloc YP/lib | suite docs | suite YP/lib |
|---|---:|---:|---:|---:|---:|
| scala-yaml 0.3.3 | 12/12 | 0.53 | 0.24-1.00× | 254/308 | 1.97 |
| Kaitai YAML 0.1 | 8/12 | 0.47 | 0.67-0.98× | 192/308 | 0.29 |

`YP/lib < 1` means YamlParse is faster; the suite ratio is measured over each
parser's own supported subset and is highly variable run to run, so it is not
comparable across rows.

### Targets and status

| Target | Status |
|---|---|
| ≤1× vs SnakeYAML where comparable (parse/load/alloc), geomean ≤1 | met on 5-run medians: parse geomean 0.52, load geomean 0.48, every median case ≤1×, alloc 0.14-0.98× |
| Suite vs SnakeYAML ≤1× | **not met** (7.62× parse, 1.18× load) - adversarial class |
| Budgets: per-doc ≤1ms (valid and error), best-of-20 totals, error ≤1.2× valid | per-document budgets met in the latest 5 runs; the error/valid total gate passed in 4 of 5 (median 1.12, range 0.67-1.25 - noise-dominated) |
| Sections without a SnakeYAML equivalent (breakdown, scaling) | exempt |

The per-key cost is ~940ns (the linear fit's fixed cost is below its noise).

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
  (`{Alternative: body}`, singleton alternatives as bare names), field names
  are transformed as a whole through `FieldNaming`, and missing-field
  defaults come from a summoned `DefaultValue` rather than from the Scala
  parameter defaults.
- **Recursive derivation needs `lazyFormat`**: `Mirror`-based derivation does
  not break the implicit recursion of self-referential case classes on its
  own.
- **Composition, schema and derivation errors carry no source mark**: the
  representation graph keeps no positions, so problems found after parsing
  (unidentified aliases, duplicate keys, invalid tags, format failures) are
  reported without line/column.
- **The yaml-test-suite parse ratio is high**: adversarial edge cases with
  exponential-ish backtracking and high run-to-run variance; the absolute
  per-document budgets are met, but the `<= 1x` comparison target is not.
- **Benchmark caveats**: a single-JVM hand-rolled harness (no JMH); ratios
  for small documents are noisy (±30% run to run), so single-run gates on
  them are indicative only.

## Milestones

1. **Toolchain**: sbt 2.1.3, Scala 3.10.1, FastParse 3.1.1, munit 1.3.6.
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
9. **User-defined classes**: `DefaultValue` field defaults,
   `DerivationConfig` (field naming, strict unknown keys), nested sum-type
   derivation, field paths in errors and `Yaml.load[A](String)`.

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

libraryDependencies += "cua.li.ti" %% "yamlparse" % "0.3.0"
```

## License

[MIT](LICENSE) © 2026 Alain FAGOT BÉAREZ

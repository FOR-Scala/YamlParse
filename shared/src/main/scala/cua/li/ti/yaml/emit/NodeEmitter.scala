package cua.li.ti.yaml.emit

import cua.li.ti.yaml.graph.*
import cua.li.ti.yaml.model.{YamlNonSpecificTag, YamlScopedTag, YamlStr, YamlTag, YamlVerbatimTag}
import cua.li.ti.yaml.schema.YamlCoreSchema
import cua.li.ti.yaml.FormatOptions

/** Emits the representation graph (`node.Node`) as YAML text.
  *
  * This emitter preserves the presentation metadata collected by the parser: scalar and collection styles, anchors,
  * aliases, tags and document markers. The output is chosen so that parsing it again yields the same event stream
  * (`YamlParser.events`) and the same composed representation.
  *
  * `FormatOptions` refines the presentation: `lineWidth` wraps plain, single-quoted and folded scalars, and
  * `styleDefaults` applies a common policy on top of the `StyleHint` of each node.
  */
object NodeEmitter:

  /** §9.2: emits a whole stream; every document carries its own markers.
    *
    * `options` should match the options used to parse: comments are re-emitted only when `preserveComments` is set
    * (§6.6).
    */
  def emitStream(docs: Vector[Document], options: FormatOptions = FormatOptions.default): String =
    val emitter = Emitter(options)
    docs.map(emitter.emitDocument).mkString

  /** §9.1: emits one document, honoring its explicit `---`/`...` markers and its preserved comments (§6.6).
    */
  def emitDocument(doc: Document, options: FormatOptions = FormatOptions.default): String =
    Emitter(options).emitDocument(doc)

  /** §7.3.1: a double-quoted rendering with escapes. */
  private[emit] def doubleQuoted(value: String): String =
    val sb = new StringBuilder("\"")
    value.foreach:
      case '\\'           => sb.append("\\\\")
      case '"'            => sb.append("\\\"")
      case '\n'           => sb.append("\\n")
      case '\t'           => sb.append("\\t")
      case '\r'           => sb.append("\\r")
      case '\b'           => sb.append("\\b")
      case '\f'           => sb.append("\\f")
      case ch if ch < ' ' => sb.append(f"\\u${ch.toInt}%04x")
      case ch             => sb.append(ch)
    sb.append('"').toString

/** One emission run, holding the presentation options. */
private final class Emitter(options: FormatOptions):

  private val lineWidth: Int = options.lineWidth
  private val policy: StyleDefaults = options.styleDefaults
  private val step: Int = math.max(options.indent, 1)

  /** Core-schema resolver used to decide whether a plain string would read back as a non-string. */
  private val core: YamlCoreSchema = new YamlCoreSchema

  def emitDocument(doc: Document): String =
    val preserve = options.preserveComments
    val leading = if preserve then commentLines(doc.leadingComments, 0) else ""
    val node = if preserve then doc.node else stripComments(doc.node)
    val start = if doc.explicitStart then "---\n" else ""
    val body = render(node, 0, flow = false)
    val bodyText = if body.isEmpty then "" else body + "\n"
    val end = if doc.explicitEnd then "...\n" else ""
    val trailing = if preserve then commentLines(doc.trailingComments, 0) else ""
    leading + start + bodyText + end + trailing

  /** Each comment on its own line at `indent`. */
  private def commentLines(comments: Vector[Comment], indent: Int): String =
    comments.map(c => " " * indent + c.toString + "\n").mkString

  /** Drops preserved comments from a graph (emitting without preservation).
    *
    * Subtrees without comments are returned unchanged, so the common case (a graph parsed without comment preservation)
    * allocates nothing.
    */
  private def stripComments(node: Node): Node =
    if !hasComments(node) then node
    else
      node match
        case s: ScalarNode   => s.copy(comments = NodeComments())
        case a: AliasNode    => a.copy(comments = NodeComments())
        case s: SequenceNode => s.copy(items = s.items.map(stripComments), comments = NodeComments())
        case m: MappingNode  =>
          m.copy(
            entries = m.entries.map { case (k, v) => (stripComments(k), stripComments(v)) },
            comments = NodeComments()
          )

  /** Whether the subtree carries any preserved comment. */
  private def hasComments(node: Node): Boolean =
    !node.comments.isEmpty || (node match
      case s: SequenceNode => s.items.exists(hasComments)
      case m: MappingNode  => m.entries.exists { case (k, v) => hasComments(k) || hasComments(v) }
      case _               => false)

  // ---- Node properties ------------------------------------------------------

  /** §6.9: anchor then tag property, in emission order. */
  private def properties(node: Node): Vector[String] =
    node.anchor.map("&" + _).toVector ++ node.tag.toVector.map(tagText)

  /** §6.9: properties followed by a space, or nothing. */
  private def propertiesInline(node: Node): String =
    val props = properties(node)
    if props.isEmpty then "" else props.mkString(" ") + " "

  /** §6.9.1: the tag property as text (`!`, `!<uri>`). */
  private def tagText(tag: YamlTag): String = tag match
    case YamlNonSpecificTag          => "!"
    case YamlVerbatimTag(uri)        => s"!<$uri>"
    case YamlScopedTag(handle, name) => s"!<$handle$name>"

  // ---- Rendering ------------------------------------------------------------

  /** §7/§8: renders a node at column `indent`, in flow or block context.
    *
    * The first line is returned without leading spaces (the caller decides where it starts); every following line
    * carries its absolute indentation.
    */
  private def render(node: Node, indent: Int, flow: Boolean): String =
    val coreText = node match
      case s: ScalarNode   => propertiesInline(s) + renderScalar(s, indent, flow)
      case a: AliasNode    => "*" + a.name
      case s: SequenceNode => renderSequence(s, indent, flow)
      case m: MappingNode  => renderMapping(m, indent, flow)
    if flow then coreText else decorate(node.comments, coreText, indent)

  /** Wraps a rendered node with its preserved comments (§6.6): full lines before it, an inline comment after it, full
    * lines after it.
    */
  private def decorate(cs: NodeComments, core: String, indent: Int): String =
    if cs.isEmpty then core
    else
      val pad = " " * indent
      val leading = cs.leading.map(c => pad + c.toString + "\n").mkString
      val inline = cs.inline match
        case Some(c) if core.isEmpty                                 => " " + c.toString
        case Some(c) if !core.contains('\n') && !core.endsWith("\n") => " " + c.toString
        case Some(c)                                                 => "\n" + pad + c.toString
        case None                                                    => ""
      val trailing = cs.trailing.map(c => "\n" + pad + c.toString).mkString
      leading + core + inline + trailing

  /** True for non-empty block-style collections (§8.2), after hints and policy. */
  private def isBlockCollection(node: Node): Boolean = node match
    case s: SequenceNode => !sequenceFlow(s, flow = false) && s.items.nonEmpty
    case m: MappingNode  => !mappingFlow(m, flow = false) && m.entries.nonEmpty
    case _               => false

  /** True for literal/folded scalars (§8.1). */
  private def isBlockScalar(node: Node): Boolean = node match
    case ScalarNode(_, ScalarStyle.Literal | ScalarStyle.Folded, _, _, _, _, _) => true
    case _                                                                      => false

  /** The body of a block collection, without leading properties. */
  private def collectionBody(node: Node, indent: Int): String = node match
    case s: SequenceNode => sequenceBody(s, indent)
    case m: MappingNode  => mappingBody(m, indent)
    case other           => render(other, indent, flow = false)

  // ---- Collections ----------------------------------------------------------

  /** Whether a sequence is rendered in flow style: the context, its own style, a hint or the policy. */
  private def sequenceFlow(node: SequenceNode, flow: Boolean): Boolean =
    if node.items.isEmpty then true
    else if node.hint == StyleHint.PreferBlock then false
    else
      flow || node.style == CollectionStyle.Flow || node.hint == StyleHint.PreferFlow ||
      (policy.flowSequencesUpTo > 0 && node.items.length <= policy.flowSequencesUpTo)

  /** Whether a mapping is rendered in flow style: the context, its own style, a hint or the policy. */
  private def mappingFlow(node: MappingNode, flow: Boolean): Boolean =
    if node.entries.isEmpty then true
    else if node.hint == StyleHint.PreferBlock then false
    else
      flow || node.style == CollectionStyle.Flow || node.hint == StyleHint.PreferFlow ||
      (policy.flowMappingsUpTo > 0 && node.entries.length <= policy.flowMappingsUpTo)

  /** §7.4.1/§8.2.1: a flow `[...]` or block `- ...` sequence. */
  private def renderSequence(node: SequenceNode, indent: Int, flow: Boolean): String =
    if sequenceFlow(node, flow) then
      propertiesInline(node) + "[" + node.items.map(render(_, indent, flow = true)).mkString(", ") + "]"
    else
      val props = properties(node)
      val prefix = if props.isEmpty then "" else props.mkString(" ") + "\n" + " " * indent
      prefix + sequenceBody(node, indent)

  /** §8.2.1: the `- ` entries of a block sequence. */
  private def sequenceBody(node: SequenceNode, indent: Int): String =
    val pad = " " * indent
    node.items
      .map: item =>
        val leading = item.comments.leading.map(c => c.toString + "\n" + pad).mkString
        leading + "-" + entry(withoutLeading(item), indent + step)
      .mkString("\n" + pad)

  /** The node without its leading comments (the caller emitted them). */
  private def withoutLeading(node: Node): Node =
    if node.comments.leading.isEmpty then node
    else node.withComments(node.comments.copy(leading = Vector.empty))

  /** §7.4.2/§8.2.2: a flow `{...}` or block `key: value` mapping. */
  private def renderMapping(node: MappingNode, indent: Int, flow: Boolean): String =
    if mappingFlow(node, flow) then
      propertiesInline(node) + "{" + node.entries.map { case (k, v) => flowEntry(k, v, indent) }.mkString(", ") + "}"
    else
      val props = properties(node)
      val prefix = if props.isEmpty then "" else props.mkString(" ") + "\n" + " " * indent
      prefix + mappingBody(node, indent)

  /** §8.2.2: the entries of a block mapping. */
  private def mappingBody(node: MappingNode, indent: Int): String =
    val pad = " " * indent
    node.entries
      .map:
        case (k, v) =>
          val leading = k.comments.leading.map(c => c.toString + "\n" + pad).mkString
          leading + mappingEntry(withoutLeading(k), v, indent)
      .mkString("\n" + pad)

  /** §8.2.2: one entry, using `? `/`: ` when the key is not simple. */
  private def mappingEntry(key: Node, value: Node, indent: Int): String =
    val rendered = renderKey(key, indent + step)
    val simple =
      !rendered.contains('\n') && rendered.length <= 1024 &&
        !isBlockCollection(key) &&
        !rendered.startsWith("- ") && !rendered.startsWith("? ") && !rendered.startsWith(": ") &&
        !rendered.contains(": ")
    if simple then rendered + aliasGap(key) + valueText(value, indent)
    else "? " + rendered + "\n" + " " * indent + valueText(value, indent)

  /** §7.1: a space is needed before `:` after an alias (its name may end in `:`). */
  private def aliasGap(key: Node): String = if key.isInstanceOf[AliasNode] then " " else ""

  /** §8.2.2: renders a mapping key, allowing a trailing `:` in plain keys. */
  private def renderKey(key: Node, indent: Int): String = key match
    case s: ScalarNode if effectiveStyle(s, flow = false) == ScalarStyle.Plain =>
      propertiesInline(s) + plain(s.value, indent, flow = false, asKey = true)
    case _ => render(key, indent, flow = false)

  /** Text following a `-` sequence indicator (§8.2.1). */
  private def entry(node: Node, indent: Int): String = node match
    case c if isBlockCollection(c) =>
      val props = properties(c)
      if props.isEmpty then " " + withCollectionComments(c, collectionBody(c, indent), indent)
      else
        " " + props.mkString(" ") + "\n" + " " * indent + withCollectionComments(c, collectionBody(c, indent), indent)
    case _ => " " + render(node, indent, flow = false)

  /** The text after a mapping `:` indicator (§8.2.2). */
  private def valueText(value: Node, indent: Int): String = value match
    case c if isBlockCollection(c) =>
      val props = properties(c)
      val inner = indent + step
      val pad = " " * inner
      if props.isEmpty then ":\n" + pad + withCollectionComments(c, collectionBody(c, inner), inner)
      else ": " + props.mkString(" ") + "\n" + pad + withCollectionComments(c, collectionBody(c, inner), inner)
    case _ if value.comments.leading.nonEmpty =>
      // a leading comment cannot follow the `:` on the same line (it would
      // swallow the value), so the value moves to its own indented line
      val inner = indent + step
      val pad = " " * inner
      val leading = value.comments.leading.map(c => c.toString + "\n" + pad).mkString
      ":\n" + pad + leading + render(withoutLeading(value), inner, flow = false)
    case _ => ": " + render(value, indent + step, flow = false)

  /** Renders a block collection body with its own comments (§6.6). The first line of `body` starts at column `indent`,
    * and the caller supplies the indentation of that first line.
    */
  private def withCollectionComments(c: Node, body: String, indent: Int): String =
    val cs = c.comments
    if cs.isEmpty then body
    else
      val pad = " " * indent
      val leading = cs.leading.map(l => l.toString + "\n" + pad).mkString
      val inline = cs.inline.map(l => " " + l.toString).getOrElse("")
      val trailing = cs.trailing.map(l => "\n" + pad + l.toString).mkString
      leading + body + inline + trailing

  /** §7.4.2: a flow mapping entry. */
  private def flowEntry(key: Node, value: Node, indent: Int): String =
    val k = render(key, indent, flow = true)
    val v = render(value, indent, flow = true)
    if k.contains('\n') then "? " + k + " : " + v
    else k + aliasGap(key) + ": " + v

  // ---- Scalars --------------------------------------------------------------

  /** The style actually used for a scalar, after its hint and the presentation policy. */
  private def effectiveStyle(node: ScalarNode, flow: Boolean): ScalarStyle =
    val quoted = if singleQuoteSafe(node.value) && policy.singleQuoteWhenPossible then ScalarStyle.SingleQuoted
    else ScalarStyle.DoubleQuoted
    node.hint match
      case StyleHint.PreferLiteral if !flow && blockSafe(node.value) => ScalarStyle.Literal
      case StyleHint.PreferFolded                                    =>
        if !flow && foldedSafe(node.value) then ScalarStyle.Folded
        else if node.style == ScalarStyle.Plain then ScalarStyle.DoubleQuoted
        else node.style
      case StyleHint.PreferQuoted =>
        if node.style == ScalarStyle.Plain then quoted else node.style
      case StyleHint.PreferPlain =>
        if plainSafeLine(node.value, flow, first = true) && !(policy.quoteAmbiguous && ambiguous(node)) then
          ScalarStyle.Plain
        else quoted
      case _ => node.style

  /** Whether the plain text of a node would read back as a non-string. An explicit tag already fixes the type. */
  private def ambiguous(node: ScalarNode): Boolean =
    if node.tag.isDefined then false
    else
      core.constructScalar(node.value, ScalarStyle.Plain, None) match
        case Right(YamlStr(text)) => text != node.value
        case Right(_)             => true
        case Left(_)              => false

  /** Whether a value can be put in single quotes. */
  private def singleQuoteSafe(value: String): Boolean =
    value.forall(ch => ch == '\n' || ch == '\t' || (ch >= ' ' && ch != '\u007f'))

  /** Whether a value can be a block scalar at all. */
  private def blockSafe(value: String): Boolean =
    value.forall(ch => ch == '\n' || ch == '\t' || ch >= ' ')

  /** Whether folded style reproduces the value exactly (no space next to a break, no trailing space). */
  private def foldedSafe(value: String): Boolean =
    blockSafe(value) && !value.contains(" \n") && !value.endsWith(" ")

  /** §7.3/§8.1: renders a scalar in its effective style. */
  private def renderScalar(node: ScalarNode, indent: Int, flow: Boolean): String =
    effectiveStyle(node, flow) match
      case ScalarStyle.Plain        => plain(node.value, indent, flow)
      case ScalarStyle.SingleQuoted => "'" + foldQuoted(node.value, indent) + "'"
      case ScalarStyle.DoubleQuoted => NodeEmitter.doubleQuoted(node.value)
      case ScalarStyle.Literal      =>
        if flow then NodeEmitter.doubleQuoted(node.value) else blockScalar(node.value, indent, folded = false)
      case ScalarStyle.Folded =>
        if flow then NodeEmitter.doubleQuoted(node.value) else blockScalar(node.value, indent, folded = true)

  /** Plain scalars: emitted verbatim when safe, folded across continuation lines when possible, quoted otherwise.
    *
    * §7.3.3: plain scalars, verbatim when safe, re-split otherwise.
    */
  private def plain(value: String, indent: Int, flow: Boolean, asKey: Boolean = false): String =
    if value.isEmpty then ""
    else if plainSafeLine(value, flow, first = true, asKey) then
      if asKey || flow then value else wrapPlain(value, indent)
    else if value.contains('\n') then splitPlain(value, indent, flow).getOrElse(NodeEmitter.doubleQuoted(value))
    else NodeEmitter.doubleQuoted(value)

  /** Wraps a one-line plain value at single spaces when every continuation line stays safe. */
  private def wrapPlain(value: String, indent: Int): String =
    wrapPieces(value, continuation = indent + step, firstIndent = indent, flow = false)
      .map(_.mkString("\n" + " " * (indent + step)))
      .getOrElse(value)

  /** Splits a single-spaced text into lines that fit `lineWidth`, or `None` when it cannot be done safely. */
  private def wrapPieces(value: String, continuation: Int, firstIndent: Int, flow: Boolean): Option[Vector[String]] =
    if lineWidth <= 0 then None
    else
      val words = value.split(" ", -1).toVector
      if words.length < 2 || words.exists(_.isEmpty) then None
      else
        val continuationWidth = lineWidth - continuation
        if continuationWidth <= 0 then None
        else
          val pieces = Vector.newBuilder[String]
          var current = words.head
          var firstLine = true
          words.tail.foreach: word =>
            val width = if firstLine then math.max(lineWidth - firstIndent, 1) else continuationWidth
            if current.length + 1 + word.length <= width then current = current + " " + word
            else
              pieces += current
              firstLine = false
              current = word
          pieces += current
          val result = pieces.result()
          if result.length < 2 then None
          else if result.tail.forall(piece => continuationSafe(piece, flow)) then Some(result)
          else None

  /** §7.3.3/§6.5: splits a plain value across folded continuation lines, or `None` when some line cannot be made safe.
    */
  private def splitPlain(value: String, indent: Int, flow: Boolean): Option[String] =
    val continuation = " " * (indent + step)
    val out = new StringBuilder
    var i = 0
    var firstLine = true
    var ok = true
    while ok && i < value.length do
      if value(i) == '\n' then
        var k = 0
        while i < value.length && value(i) == '\n' do
          k += 1; i += 1
        out.append("\n" * (k + 1)) // one break folds to a space; blanks keep newlines
        if i < value.length then out.append(continuation)
      else
        var j = i
        while j < value.length && value(j) != '\n' do j += 1
        splitUnsafeLine(value.substring(i, j), flow, first = firstLine) match
          case None         => ok = false
          case Some(chunks) =>
            val expanded = chunks.flatMap: chunk =>
              wrapPieces(chunk, continuation.length, indent, flow).getOrElse(Vector(chunk))
            expanded.zipWithIndex.foreach: (chunk, c) =>
              if c > 0 then out.append("\n").append(continuation)
              out.append(chunk)
            i = j
            firstLine = false
    if ok then Some(out.toString) else None

  /** Splits a line at spaces until each piece is safe to start a line (§7.3.3), or `None` when that is impossible. */
  private def splitUnsafeLine(line: String, flow: Boolean, first: Boolean): Option[Vector[String]] =
    /** Whether `text` can start a line in this position (§7.3.3). */
    def safe(text: String, isFirst: Boolean): Boolean =
      text.nonEmpty && !text.startsWith(" ") && !text.endsWith(" ") && !text.endsWith(":") &&
        (if isFirst then plainSafeLine(text, flow, first = true) else continuationSafe(text, flow))

    if safe(line, first) then Some(Vector(line))
    else
      val words = line.split(" ", -1).toVector
      if words.exists(_.isEmpty) then None // runs of spaces cannot be reproduced
      else
        val pieces = Vector.newBuilder[String]
        var current = ""
        var isFirst = first
        words.foreach: word =>
          val candidate = if current.isEmpty then word else current + " " + word
          if current.nonEmpty && !safe(candidate, isFirst) then
            pieces += current
            current = word
            isFirst = false
          else current = candidate
        if current.nonEmpty then pieces += current
        val result = pieces.result()
        val valid = result.zipWithIndex.forall: (piece, i) =>
          safe(piece, i == 0 && first)
        if valid then Some(result) else None

  /** §7.3.3: whether a line can be emitted as plain text here. */
  private def plainSafeLine(value: String, flow: Boolean, first: Boolean, asKey: Boolean = false): Boolean =
    if value.isEmpty then true
    else if value.contains('\n') || value.contains('\r') then false
    else if value.head == ' ' || value.head == '\t' || value.last == ' ' || value.last == '\t' then false
    // a block key `:` is emitted as `:: value`: the first colon is content, the second the indicator
    else if asKey && !flow && value == ":" then true
    else if !(if first then plainFirstSafe(value, flow) else continuationSafe(value, flow)) then false
    else if value.contains(": ") || value.contains(" #") then false
    else if value.endsWith(":") && !(asKey && !flow) then false
    else if flow && value.exists(ch => ",[]{}".contains(ch)) then false
    else true

  /** §7.3.3: `ns-plain-first` check. */
  private def plainFirstSafe(value: String, flow: Boolean): Boolean =
    val first = value.head
    if first == '#' then false
    else if "-?:".contains(first) then value.length > 1 && value(1) != ' ' && !(flow && ",[]{}\"'".contains(value(1)))
    else if flow && ",[]{}&*!|>'\"%@`".contains(first) then false
    else if !flow && "[]{}&*!|>'\"%@`".contains(first) then false
    else true

  /** §7.3.3: whether a folded continuation line is safe. */
  private def continuationSafe(value: String, flow: Boolean): Boolean =
    value.nonEmpty &&
      !"#".contains(value.head) &&
      !(flow && ",[]{}".contains(value.head)) &&
      !value.contains(": ") &&
      !value.contains(" #") &&
      !(flow && value.exists(ch => ",[]{}".contains(ch)))

  /** §7.3.2/§6.5: folds a single-quoted value, doubling quotes and keeping continuation lines indented.
    *
    * `k` line breaks in the value need `k + 1` breaks in the source (a single break folds to a space, the rest are kept
    * as newlines).
    */
  private def foldQuoted(value: String, indent: Int): String =
    val continuation = " " * (indent + step)
    val escaped = new StringBuilder
    var i = 0
    while i < value.length do
      if value(i) == '\n' then
        var k = 0
        while i < value.length && value(i) == '\n' do
          k += 1; i += 1
        escaped.append("\n" * (k + 1)).append(continuation)
      else
        if value(i) == '\'' then escaped.append("''") else escaped.append(value(i))
        i += 1
    val text = escaped.toString
    if lineWidth > 0 && !value.contains('\n') then
      wrapText(text, continuation = indent + step, firstIndent = indent)
        .map(_.mkString("\n" + continuation))
        .getOrElse(text)
    else text

  /** Greedily wraps a single-spaced text without any YAML-safety restriction (used inside quoted and block scalars,
    * where a single break folds back to a space).
    */
  private def wrapText(value: String, continuation: Int, firstIndent: Int): Option[Vector[String]] =
    if lineWidth <= 0 then None
    else
      val words = value.split(" ", -1).toVector
      if words.length < 2 || words.exists(_.isEmpty) then None
      else
        val continuationWidth = lineWidth - continuation
        if continuationWidth <= 0 then None
        else
          val pieces = Vector.newBuilder[String]
          var current = words.head
          var firstLine = true
          words.tail.foreach: word =>
            val width = if firstLine then math.max(lineWidth - firstIndent, 1) else continuationWidth
            if current.length + 1 + word.length <= width then current = current + " " + word
            else
              pieces += current
              firstLine = false
              current = word
          pieces += current
          val result = pieces.result()
          if result.length < 2 then None else Some(result)

  // ---- Block scalars --------------------------------------------------------

  /** §8.1.1: a literal or folded block scalar with chomping and, when the content starts with a space, an explicit
    * indentation indicator.
    */
  private def blockScalar(value: String, contentIndent: Int, folded: Boolean): String =
    val header = if folded then ">" else "|"
    val trailingBreaks = value.reverse.takeWhile(_ == '\n').length
    val body = if trailingBreaks == 0 then value else value.dropRight(trailingBreaks)
    val chomp =
      if trailingBreaks == 0 then "-"
      else if trailingBreaks == 1 && body.nonEmpty then ""
      else "+"
    val indicator =
      val firstContent = body.split("\n", -1).find(_.nonEmpty).getOrElse("")
      if firstContent.startsWith(" ") then "2" else ""
    // With an explicit indicator the content must really sit at the marked
    // column; at the document root the natural indent is 0 but the mark is 2.
    val effectiveIndent = if indicator.nonEmpty then math.max(contentIndent, 2) else contentIndent
    val lines =
      if folded then foldBody(body, effectiveIndent)
      else body.split("\n", -1).toVector.map(line => if line.isEmpty then "" else " " * effectiveIndent + line)
    val extraEmpty = if chomp == "+" then trailingBreaks - 1 else 0
    header + indicator + chomp + "\n" + lines.mkString("\n") + "\n" * extraEmpty

  /** §8.1.1.2: emits folded content that folding turns back into `body`. */
  private def foldBody(body: String, contentIndent: Int): Vector[String] =
    if body.isEmpty then Vector("")
    else
      val out = Vector.newBuilder[String]
      val lines = body.split("\n", -1).toVector

      /** §8.1.1.2: a line starting with white space is a spaced line. */
      def moreIndented(line: String): Boolean = line.startsWith(" ") || line.startsWith("\t")

      // Leading run of empty lines.
      var start = 0
      while start < lines.length && lines(start).isEmpty do start += 1
      if start > 0 then out ++= Vector.fill(start)("")

      var i = start
      while i < lines.length do
        // Wrapped pieces are consecutive source lines: each single break folds back to a space.
        wrapBlockLine(lines(i), contentIndent).foreach(piece => out += " " * contentIndent + piece)
        var j = i + 1
        while j < lines.length && lines(j).isEmpty do j += 1
        val run = j - i - 1
        if j < lines.length then
          val literalBreaks = moreIndented(lines(i)) || moreIndented(lines(j))
          val blankLines = if literalBreaks then run else run + 1
          out ++= Vector.fill(blankLines)("")
        i = j
      out.result()

  /** Splits a long normal line of folded content at single spaces: a break between normal lines folds back to a space.
    * More-indented (spaced) lines are left alone, their breaks are literal.
    */
  private def wrapBlockLine(line: String, contentIndent: Int): Vector[String] =
    if line.isEmpty || line.startsWith(" ") || line.startsWith("\t") then Vector(line)
    else wrapText(line, continuation = contentIndent, firstIndent = contentIndent).getOrElse(Vector(line))

package cua.li.ti.yaml.compose

import cua.li.ti.yaml.graph.*
import cua.li.ti.yaml.schema.YamlSchema
import cua.li.ti.yaml.model.{YamlAlias, YamlMap, YamlMapNode, YamlNode}

import scala.collection.mutable

/** Composes representation nodes into the YamlNode representation graph: resolves aliases through anchors, detects
  * unidentified aliases and builds nodes with the selected schema.
  */
object Composer:

  /** §3.2.2: composes every document of a stream into the representation graph. */
  def composeAll(docs: Vector[Document], schema: YamlSchema): Either[String, Vector[YamlNode]] =
    docs.foldLeft[Either[String, Vector[YamlNode]]](Right(Vector.empty)): (acc, doc) =>
      for done <- acc; node <- compose(doc, schema) yield done :+ node

  /** §3.2.2 / §10: composes one document, resolving tags through the schema. */
  def compose(doc: Document, schema: YamlSchema): Either[String, YamlNode] =
    schema.reset()
    new ComposeRun(schema).node(doc.node)

private final class ComposeRun(schema: YamlSchema):
  private val anchors = mutable.Map.empty[String, YamlNode]
  private val inProgress = mutable.Set.empty[String]

  /** Recursively resolves a representation node: aliases (§7.1) are looked up in the anchor table and collections are
    * constructed by the schema (§10).
    */
  def node(n: Node): Either[String, YamlNode] = n match
    case AliasNode(name, _) =>
      anchors.get(name) match
        case Some(value) => Right(value)
        // A self-reference cannot be represented by the immutable AST:
        // keep it as an alias (partial representation) instead of looping.
        case None if inProgress.contains(name) => Right(YamlAlias(name))
        case None                              => Left(s"unidentified alias '*$name'")

    case s: ScalarNode =>
      schema
        .constructScalar(s.value, s.style, s.tag)
        .map: constructed =>
          s.anchor.foreach(a => anchors.put(a, constructed))
          constructed

    case s: SequenceNode =>
      // A mapping can pre-register a mutable placeholder and fill it later, so
      // a self-alias inside it resolves to the mapping itself. An immutable
      // YamlSeq has no such placeholder: a self-alias seen while the items are
      // built degrades to YamlAlias (a partial representation, see the alias
      // case above).
      s.anchor.foreach(inProgress += _)
      val items = Vector.newBuilder[YamlNode]
      var failure: String = null
      val iterator = s.items.iterator
      while failure == null && iterator.hasNext do
        node(iterator.next()) match
          case Right(value) => items += value
          case Left(err)    => failure = err
      val parsed = if failure == null then Right(items.result()) else Left(failure)
      val result = parsed.flatMap(schema.constructSequence(_, s.tag))
      s.anchor.foreach: a =>
        inProgress -= a
        result.foreach(anchors.put(a, _))
      result

    case m: MappingNode =>
      val placeholder = m.anchor.map(_ => YamlMap(mutable.LinkedHashMap.empty[YamlNode, YamlNode]))
      (m.anchor, placeholder) match
        case (Some(name), Some(ph)) => anchors.put(name, ph)
        case _                      => ()
      m.anchor.foreach(inProgress += _)
      val entries = Vector.newBuilder[(YamlNode, YamlNode)]
      var failure: String = null
      val iterator = m.entries.iterator
      while failure == null && iterator.hasNext do
        val (k, v) = iterator.next()
        node(k) match
          case Left(err) => failure = err
          case Right(ck) =>
            node(v) match
              case Left(err) => failure = err
              case Right(cv) => entries += ((ck, cv))
      val parsed = if failure == null then Right(entries.result()) else Left(failure)
      val result = parsed.flatMap(schema.constructMapping(_, m.tag))
      m.anchor.foreach(inProgress -= _)
      (result, placeholder) match
        case (Right(constructed: YamlMapNode), Some(ph)) =>
          ph.pairs ++= constructed.pairs
          anchors.put(m.anchor.get, ph)
          Right(ph)
        case (Right(other), _) =>
          m.anchor.foreach(anchors.put(_, other))
          Right(other)
        case (Left(err), _) =>
          m.anchor.foreach(anchors.remove)
          Left(err)

package cua.li.ti.yaml.format

import scala.deriving.Mirror

/** Reads the parameter defaults of a case class from its companion (Scala.js: no reflection).
  *
  * Scala.js has no `java.lang.reflect`, so the companion default getters cannot be looked up: derivation falls back to
  * an explicit `DefaultValue` or to the field format (an `Option` field defaults to `None`).
  */
private[format] object MirrorDefaults:

  /** No defaults are available without reflection. */
  def defaults[A](mirror: Mirror.ProductOf[A], arity: Int): List[Option[() => Option[Any]]] =
    List.fill(arity)(None)

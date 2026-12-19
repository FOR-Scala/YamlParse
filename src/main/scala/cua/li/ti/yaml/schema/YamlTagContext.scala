package cua.li.ti.yaml.schema

import scala.collection.mutable

/** §6.8.2: tag handle -> prefix table for one document (defaults `!` and `!!`). */
case class YamlTagContext():
  private val tags = mutable.Map[String, String]()
  reset()

  /** §6.8.2: restores the default handles (`!` and `!!`). */
  def reset(): Unit =
    tags.clear()
    tags.put("!!", "tag:yaml.org,2002:")
    tags.put("!", "!")

  /** §6.8.2: registers a `%TAG` handle. */
  def define(handle: String, prefix: String): Unit =
    tags.put(handle, prefix)

  /** §6.8.2: whether a handle is defined. */
  def isDefined(handle: String): Boolean = tags.contains(handle)

  /** §6.8.2: the prefix of a handle (empty when undefined). */
  def prefix(handle: String): String =
    tags.getOrElse(handle, "")

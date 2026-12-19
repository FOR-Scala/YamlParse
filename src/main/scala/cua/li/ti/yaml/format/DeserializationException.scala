package cua.li.ti.yaml.format

import scala.util.{Failure, Try}

/** Failure of a read (construction) operation. */
case class DeserializationException(msg: String, cause: Throwable = null, fieldNames: List[String] = Nil)
    extends RuntimeException(msg, cause)

/** Builds a failed `Try` with a [[DeserializationException]]. */
private[format] object DeserializationFailure:
  def apply(msg: String, cause: Throwable = null, fieldNames: List[String] = Nil): Try[Nothing] =
    Failure(new DeserializationException(msg, cause, fieldNames))

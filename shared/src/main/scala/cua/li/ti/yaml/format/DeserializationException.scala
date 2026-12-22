package cua.li.ti.yaml.format

import scala.util.{Failure, Try}

/** Failure of a read (construction) operation.
  *
  * `fieldNames` is the path from the document root to the failing field, outermost first; sequence indices are written
  * as `[i]` and mapping keys as `[key]`, so `List("perguntas", "[2]", "nsnr")` renders as `perguntas[2].nsnr`.
  */
case class DeserializationException(msg: String, cause: Throwable = null, fieldNames: List[String] = Nil)
    extends RuntimeException(msg, cause)

/** Builds a failed `Try` with a [[DeserializationException]].
  *
  * Public so that formats written outside this library can fail with the same structured error.
  */
object DeserializationFailure:
  def apply(msg: String, cause: Throwable = null, fieldNames: List[String] = Nil): Try[Nothing] =
    Failure(new DeserializationException(msg, cause, fieldNames))

/** Path-tracking helpers shared by the formats: every nested failure keeps the field, index or key that led to it.
  *
  * Public so that custom formats (for example mutable or domain collections) contribute to the same path.
  */
object FieldPath:

  /** Prefixes a failure with a field name. */
  def atField[A](name: String)(t: Try[A]): Try[A] = t match
    case Failure(e: DeserializationException) => Failure(e.copy(fieldNames = name :: e.fieldNames))
    case other                                => other

  /** Prefixes a failure with a sequence index. */
  def atIndex[A](index: Int)(t: Try[A]): Try[A] = t match
    case Failure(e: DeserializationException) => Failure(e.copy(fieldNames = s"[$index]" :: e.fieldNames))
    case other                                => other

  /** Prefixes a failure with a mapping key. */
  def atKey[A](key: String)(t: Try[A]): Try[A] = t match
    case Failure(e: DeserializationException) => Failure(e.copy(fieldNames = s"[$key]" :: e.fieldNames))
    case other                                => other

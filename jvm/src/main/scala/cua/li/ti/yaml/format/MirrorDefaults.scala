package cua.li.ti.yaml.format

import scala.deriving.Mirror
import scala.util.control.NonFatal

/** Reads the parameter defaults of a case class from its companion (JVM: reflection).
  *
  * Scala 3 exposes parameter defaults as `$lessinit$greater$default$N` (or `apply$default$N`) methods of the companion
  * object, which is also the runtime `Mirror.ProductOf` instance of the case class. The lookup is guarded: a mirror
  * without those methods (a hand-written mirror) simply yields no defaults.
  */
private[format] object MirrorDefaults:

  /** Default getters by companion class, resolved once (the values are invoked per read, as Scala does per
    * construction).
    */
  private val cache =
    new java.util.concurrent.ConcurrentHashMap[Class[?], List[Option[java.lang.reflect.Method]]]()

  /** A getter for each parameter default, in declaration order (invoked per read; `None` when the getter fails). */
  def defaults[A](mirror: Mirror.ProductOf[A], arity: Int): List[Option[() => Option[Any]]] =
    methods(mirror, arity).map(_.map(method => () => invoke(method, mirror)))

  /** The default getter of each parameter, in declaration order. */
  private def methods[A](mirror: Mirror.ProductOf[A], arity: Int): List[Option[java.lang.reflect.Method]] =
    try cache.computeIfAbsent(mirror.getClass, cls => find(cls, arity))
    catch
      // Reflection may be missing entirely: no defaults then.
      case _: LinkageError => List.fill(arity)(None)
      case NonFatal(_)     => List.fill(arity)(None)

  /** Invokes a default getter on the companion instance (`Some(null)` is a real default). */
  private def invoke[A](method: java.lang.reflect.Method, mirror: Mirror.ProductOf[A]): Option[Any] =
    try Some(method.invoke(mirror))
    catch
      case _: LinkageError => None
      case NonFatal(_)     => None

  private def find(companion: Class[?], arity: Int): List[Option[java.lang.reflect.Method]] =
    val methods = companion.getMethods
    (1 to arity).toList.map: index =>
      def named(name: String): Option[java.lang.reflect.Method] =
        methods.find(m => m.getName == name && m.getParameterCount == 0)
      named(s"$$lessinit$$greater$$default$$$index").orElse(named(s"apply$$default$$$index"))

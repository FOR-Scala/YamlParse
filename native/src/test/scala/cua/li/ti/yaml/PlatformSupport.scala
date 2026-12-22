package cua.li.ti.yaml

/** What the test platform supports. */
object PlatformSupport:

  /** `java.lang.reflect` exists, so case class parameter defaults can be looked up (JVM only). */
  val reflection: Boolean = false

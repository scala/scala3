package xsbt

import org.junit.Test
import org.junit.Assert.*

import xsbti.api.Def
import xsbt.api.HashAPI

import java.io.File
import java.net.URLClassLoader

/** The hash of an inline method must not depend on the JVM that computes it. */
class InlineHashStabilitySpecification:
  import InlineHashStabilitySpecification.*

  // i27839
  @Test
  def inlineMethodCallingIntrinsic(): Unit =
    assertStableHash("inline def size(): Int = scala.compiletime.constValue[3]")

  // i27839
  @Test
  def inlineMethodCallingInlineMethod(): Unit =
    assertStableHash(
      """|inline def twice(x: Int): Int = x * 2
         |inline def size(): Int = twice(3)""".stripMargin)

  @Test
  def inlineMethodCallingPolymorphicInlineMethod(): Unit =
    assertStableHash(
      """|inline def same[A](x: A): A = x
         |inline def size(): Int = same(3)""".stripMargin)

  @Test
  def changesToNestedInlineMethod(): Unit =
    def caller(nested: String) = hash(s"$nested\ninline def size(): Long = twice(3)")
    val original = caller("inline def twice(x: Int): Int = x * 2")
    assertNotEquals(original, caller("inline def twice(x: Int): Int = x + x + 0"))
    assertNotEquals(original, caller("inline def twice(x: Long): Long = x * 2"))
    assertNotEquals(original, caller("inline def twice(inline x: Int): Int = x * 2"))

  @Test
  def changesToPrivateNestedInlineMethod(): Unit =
    def caller(body: String) = hash(
      s"""|object Lib {
          |  private inline def twice(x: Int): Int = $body
          |  inline def size(): Int = twice(3)
          |}""".stripMargin)
    assertNotEquals(caller("x * 2"), caller("x + x"))

  /** Hash `src` in two class loaders that share no classes, each of which thus has its own
   *  instances of the Java enums of the Zinc API, like two JVMs would.
   */
  private def assertStableHash(src: String): Unit =
    def isolatedHash: Any =
      val classpath = System.getProperty("java.class.path").split(File.pathSeparator).map(File(_).toURI.toURL)
      val loader = new URLClassLoader(classpath, ClassLoader.getPlatformClassLoader)
      try
        loader.loadClass(classOf[InlineHashStabilitySpecification].getName)
          .getMethod("hash", classOf[String])
          .invoke(null, src)
      finally loader.close()
    assertEquals(isolatedHash, isolatedHash)

object InlineHashStabilitySpecification:
  /** The Zinc hash of the method `size` defined in `src`. */
  def hash(src: String): Int =
    val apis = new ScalaCompilerForUnitTesting().extractApiFromSrc(s"package repro\n$src")
    val definition = apis.iterator.flatMap(_.structure().declared()).collectFirst:
      case method: Def if method.name() == "size" => method
    HashAPI(definition.get)

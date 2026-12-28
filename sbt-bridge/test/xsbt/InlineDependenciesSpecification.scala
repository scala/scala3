package xsbt

import dotty.tools.xsbt.CompilerBridge
import sbt.io.IO
import xsbti.{TestCallback, TestCompileProgress}
import xsbti.api.DependencyContext.*
import xsbti.compile.SingleOutput

import java.io.File
import org.junit.Test
import org.junit.Assert.*

/** The expansion of an inline call can drop references that determined it,
 *  the class containing the call must still depend on them.
 */
class InlineDependenciesSpecification:

  /** The names used by each class when compiling `srcs` together. */
  private def usedNames(srcs: String*): Map[String, Set[String]] =
    new ScalaCompilerForUnitTesting().extractUsedNamesFromSrc(srcs*)

  private def assertUses(used: Map[String, Set[String]], className: String, name: String): Unit =
    assertTrue(s"$className must use $name, but only uses ${used(className)}", used(className).contains(name))

  // i27840
  @Test
  def typeArgumentOfCallExpandedInTyper(): Unit =
    val used = usedNames(
      "object Cfg { type Size = 3 }",
      "object Test { def size(): Int = scala.compiletime.constValue[Cfg.Size] }")
    assertUses(used, "Test", "Size")

  // i27840
  @Test
  def typeArgumentOfCallInInlineBody(): Unit =
    val used = usedNames(
      "object Cfg { type Size = 3 }",
      "object Lib { inline def size(): Int = scala.compiletime.constValue[Cfg.Size] }",
      "object Test { def size(): Int = Lib.size() }")
    assertUses(used, "Test", "Size")

  @Test
  def typeScrutineeInInlineBody(): Unit =
    val used = usedNames(
      "object Cfg { type Elem = Int }",
      """|import scala.compiletime.erasedValue
         |object Lib {
         |  inline def isInt: Boolean = inline erasedValue[Cfg.Elem] match
         |    case _: Int => true
         |    case _ => false
         |}""".stripMargin,
      "object Test { def isInt: Boolean = Lib.isInt }")
    assertUses(used, "Test", "Elem")

  // i27809
  @Test
  def scalaConstantInInlineBody(): Unit =
    val used = usedNames(
      """object Cfg { final val limit = 3; final val name = "s3" }""",
      """|object Lib {
         |  inline def max(): Int = Cfg.limit
         |  inline def label(): String = "v=" + Cfg.name
         |}""".stripMargin,
      "object Test { def max(): Int = Lib.max() }",
      "object Test2 { def label(): String = Lib.label() }")
    assertUses(used, "Test", "limit")
    assertUses(used, "Test2", "name")

  @Test
  def sameInlineMethodCalledFromTwoClasses(): Unit =
    val used = usedNames(
      "object Cfg { final val limit = 3 }",
      "object Lib { inline def max(): Int = Cfg.limit }",
      """|object Test { def max(): Int = Lib.max() }
         |object Test2 { def max(): Int = Lib.max() }""".stripMargin)
    assertUses(used, "Test", "limit")
    assertUses(used, "Test2", "limit")

  @Test
  def constantInTransparentInlineBody(): Unit =
    val used = usedNames(
      "object Cfg { final val limit = 3 }",
      "object Lib { transparent inline def max(): Int = Cfg.limit }",
      "object Test { def max(): Int = Lib.max() }")
    assertUses(used, "Test", "limit")

  @Test
  def constantInNestedInlineBody(): Unit =
    val used = usedNames(
      "object Cfg { final val limit = 3 }",
      """|object Lib {
         |  inline def max(): Int = Cfg.limit
         |  inline def next(): Int = max() + 1
         |}""".stripMargin,
      "object Test { def next(): Int = Lib.next() }")
    assertUses(used, "Test", "limit")

  @Test
  def constantInLocalDefinitionOfInlineBody(): Unit =
    val used = usedNames(
      "object Cfg { final val limit = 3 }",
      "object Lib { inline def max(): Int = { def local = Cfg.limit; local } }",
      "object Test { def max(): Int = Lib.max() }")
    assertUses(used, "Test", "limit")

  @Test
  def definitionsOfInlineBodyAreNotDependencies(): Unit =
    val lib =
      """|object Lib {
         |  inline def task[T](x: T): Runnable = {
         |    class Base extends Runnable { def run(): Unit = scala.compiletime.summonInline[T <:< Any] }
         |    class Task extends Base
         |    new Task
         |  }
         |}""".stripMargin
    val output = new ScalaCompilerForUnitTesting().compileSrcs(List(List(lib), List("object Test { val task = Lib.task(1) }")))
    val analysis = output.analysis
    assertEquals(Set("Lib$"), analysis.binaryDependencies.map(_._2).toSet.filter(_.startsWith("Lib")))
    assertEquals(Set.empty, analysis.usedNames("Test").intersect(Set("T", "x")))

  // i27809
  @Test
  def javaConstantInInlineBody(): Unit =
    val temp = IO.createTemporaryDirectory
    def src(name: String, content: String): File =
      val file = new File(temp, name)
      IO.write(file, content)
      file
    val srcs = Array(
      src("Limits.java", "public final class Limits { public static final int MAX = 3; }"),
      src("Lib.scala", "object Lib { inline def max(): Int = Limits.MAX }"),
      src("Test.scala", "object Test { def max(): Int = Lib.max() }"))

    val callback = new TestCallback
    new CompilerBridge().run(
      srcs.map(f => new TestVirtualFile(f.toPath)),
      new TestDependencyChanges,
      Array("-usejavacp", "-d", temp.getAbsolutePath, "-Yforce-sbt-phases"),
      new SingleOutput { def getOutputDirectory(): File = temp },
      callback,
      new TestReporter,
      new TestCompileProgress,
      new TestLogger,
    )

    assertUses(callback.usedNames, "Test", "MAX")
    assertTrue(callback.classDependencies.contains(("Limits", "Test", DependencyByMemberRef)))

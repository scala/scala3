package dotty.tools.pc.tests

import java.net.URI

import scala.language.unsafeNulls
import scala.meta.internal.jdk.CollectionConverters.*
import scala.meta.internal.metals.CompilerVirtualFileParams
import scala.meta.internal.metals.EmptyCancelToken
import scala.meta.internal.pc.PcReferencesRequest

import dotty.tools.pc.base.BasePCSuite
import dotty.tools.pc.utils.RangeReplace

import org.eclipse.lsp4j.jsonrpc.messages.Either as JEither
import org.junit.Test

class PcReferencesSuite extends BasePCSuite with RangeReplace {
  def check(
      original: String
  ): Unit =
    val edit = original.replaceAll("(<<|>>)", "")
    val expected = original.replaceAll("@@", "")
    val base = original.replaceAll("(<<|>>|@@)", "")

    val (code, offset) = params(edit, "Highlight.scala")
    val ranges = presentationCompiler
      .references(
        PcReferencesRequest(
          CompilerVirtualFileParams(
            URI.create("file:/Highlight.scala"),
            code,
            EmptyCancelToken
          ),
          includeDefinition = false,
          offsetOrSymbol = JEither.forLeft(offset)
        )
      )
      .get()
      .asScala
      .flatMap(_.locations().asScala.map(_.getRange()))
      .toList

    assertEquals(
      renderRangesAsString(base, ranges),
      expected,
      "references should match"
    )

  /** Asserts the semanticdb symbol of the references of the symbol at `@@` */
  def checkSymbol(original: String, symbol: String): Unit =
    val (code, offset) = params(original, "Highlight.scala")
    val symbols = presentationCompiler
      .references(
        PcReferencesRequest(
          CompilerVirtualFileParams(
            URI.create("file:/Highlight.scala"),
            code,
            EmptyCancelToken
          ),
          includeDefinition = true,
          offsetOrSymbol = JEither.forLeft(offset)
        )
      )
      .get()
      .asScala
      .map(_.symbol())
      .toList
    assertEquals(symbols, List(symbol), "symbols should match")

  private val selectable =
    """|package example
       |
       |object SelectableCalls:
       |  trait Vehicle extends reflect.Selectable:
       |    val wheels: Int
       |  val i3 = new Vehicle:
       |    val wheels = 4
       |    val range = 240
       |    def charge(kw: Int) = kw
       |  val V: Object { def scalameta: String } = new:
       |    def scalameta = "4.0"
       |""".stripMargin

  /** `selectable` with the offset in the first occurrence of `name` */
  private def selectableAt(name: String): String =
    val start = selectable.indexOf(name) + 1
    selectable.substring(0, start) + "@@" + selectable.substring(start)

  @Test def `selectable-member-symbol` =
    checkSymbol(selectableAt("range"), "example/SelectableCalls.i3.$anon#range.")

  @Test def `selectable-member-param-symbol` =
    checkSymbol(selectableAt("kw:"), "example/SelectableCalls.i3.$anon#charge().(kw)")

  @Test def `refinement-member-symbol` =
    checkSymbol(selectableAt("scalameta:"), "example/SelectableCalls.V.scalameta().")

  @Test def `implicit-args` =
    check(
      """|package example
         |
         |class Bar(i: Int)
         |
         |object Hello {
         |  def m(i: Int)(implicit b: Bar) = ???
         |  val foo = {
         |    implicit val ba@@rr: Bar = new Bar(1)
         |    m(3)<<>>
         |  }
         |}
         |""".stripMargin
    )

  @Test def `implicit-args-2` =
    check(
      """|package example
        |
        |class Bar(i: Int)
        |class Foo(implicit b: Bar)
        |
        |object Hello {
        |  implicit val ba@@rr: Bar = new Bar(1)
        |  val foo = new Foo<<>>
        |}
        |""".stripMargin
    )

  @Test def `case-class` =
    check(
      """|case class Ma@@in(i: Int)
         |""".stripMargin
    )

  @Test def `case-class-with-implicit` =
    check(
      """"|case class A()(implicit val fo@@o: Int)
          |""".stripMargin
    )

  @Test def `prefix-member` =
    check(
      """|package example
         |
         |class User {
         |  def unary_- : User = this
         |}
         |
         |object Hello {
         |  val user = User()
         |  val a = <<@@->>user
         |  val b = <<->>user
         |}
         |""".stripMargin
    )

  @Test def `select-long-qualifier` =
    check(
      s"""|object Main {
          |  class A {
          |    def foo = 1
          |  }
          |  val a = {
          |${("//" + "x" * 64 + "\n") * 64}
          |    A()
          |  }.<<fo@@o>>
          |}""".stripMargin
    )
}

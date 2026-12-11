package dotty.tools.pc.tests

import java.net.URI

import dotty.tools.dotc.semanticdb.{DocumentPrinter, TextDocument}
import dotty.tools.pc.base.BasePCSuite

import org.junit.Test

class PcSemanticdbSuite extends BasePCSuite:

  @Test def `simple` =
    check(
      """|package a
         |
         |object O {
         |  val a = 123
         |  val b = a + 1
         |}""".stripMargin,
      """|package a
         |
         |object O/*<-a::O.*/ {
         |  val a/*<-a::O.a.*/ = 123
         |  val b/*<-a::O.b.*/ = a/*->a::O.a.*/ +/*->scala::Int#`+`(+4).*/ 1
         |}
         |""".stripMargin
    )

  @Test def `worksheet` =
    check(
      """|import $ivy.`org.kohsuke:github-api:1.114`
         |
         |object O {
         |  val a = 123
         |  val b = a + 1
         |}""".stripMargin,
      // local0 comes most likely from the script object use to wrap ScriptSource
      """|import $ivy.`org.kohsuke:github-api:1.114`
         |
         |object O/*<-_empty_::O.*/ {
         |  val a/*<-_empty_::O.a.*/ = 123
         |  val b/*<-_empty_::O.b.*/ = a/*->_empty_::O.a.*/ +/*->scala::Int#`+`(+4).*/ 1
         |}
         |""".stripMargin,
      filename = "A.worksheet.sc"
    )

  @Test def i18773 =
    check(
      """|package a
         |
         |trait Accumulator[T <: BigInt | BigDecimal] {
         |  def observe(n: T): Accumulator[T]
         |  def observe(bi: BigInt): Accumulator[T]
         |}
         |
         |class DiscreteAccumulator extends Accumulator[BigInt] {
         |  override def observe(bi: BigInt): DiscreteAccumulator = ???
         |}
         |""".stripMargin,
      """|package a
         |
         |trait Accumulator/*<-a::Accumulator#*/[T/*<-a::Accumulator#[T]*/ <: BigInt/*->scala::package.BigInt#*/ |/*->scala::`|`#*/ BigDecimal/*->scala::package.BigDecimal#*/] {
         |  def observe/*<-a::Accumulator#observe().*/(n/*<-a::Accumulator#observe().(n)*/: T/*->a::Accumulator#[T]*/): Accumulator/*->a::Accumulator#*/[T/*->a::Accumulator#[T]*/]
         |  def observe/*<-a::Accumulator#observe(+1).*/(bi/*<-a::Accumulator#observe(+1).(bi)*/: BigInt/*->scala::package.BigInt#*/): Accumulator/*->a::Accumulator#*/[T/*->a::Accumulator#[T]*/]
         |}
         |
         |class DiscreteAccumulator/*<-a::DiscreteAccumulator#*/ extends Accumulator/*->a::Accumulator#*/[BigInt/*->scala::package.BigInt#*/] {
         |  override def observe/*<-a::DiscreteAccumulator#observe().*/(bi/*<-a::DiscreteAccumulator#observe().(bi)*/: BigInt/*->scala::package.BigInt#*/): DiscreteAccumulator/*->a::DiscreteAccumulator#*/ = ???/*->scala::Predef.`???`().*/
         |}
         |""".stripMargin
    )

  def check(
      original: String,
      expected: String,
      filename: String = "A.scala"
  ): Unit =
    val uri = new URI(s"file:///$filename")
    val doc = presentationCompiler.semanticdbTextDocument(uri, original)
    val obtained = DocumentPrinter.textDocumentPrettyPrint(doc.get())
    assertNoDiff(expected, obtained)

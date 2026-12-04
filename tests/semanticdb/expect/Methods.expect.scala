package example

import scala.math.Ordering/*->scala::math::Ordering.*//*->scala::math::Ordering#*/
import scala.language/*->scala::language.*/.existentials/*->scala::language.existentials.*/

class Methods/*<-example::Methods#*/[T/*<-example::Methods#[T]*/] {
  class List/*<-example::Methods#List#*/[T/*<-example::Methods#List#[T]*/]
  type AList/*<-example::Methods#AList#*/[T/*<-example::Methods#AList#[T]*/] = List/*->example::Methods#List#*/[T/*->example::Methods#AList#[T]*/]
  def m1/*<-example::Methods#m1().*/ = ???/*->scala::Predef.`???`().*/
  def m2/*<-example::Methods#m2().*/() = ???/*->scala::Predef.`???`().*/
  def m3/*<-example::Methods#m3().*/(x/*<-example::Methods#m3().(x)*/: Int/*->scala::Int#*/) = ???/*->scala::Predef.`???`().*/
  def m4/*<-example::Methods#m4().*/(x/*<-example::Methods#m4().(x)*/: Int/*->scala::Int#*/)(y/*<-example::Methods#m4().(y)*/: Int/*->scala::Int#*/) = ???/*->scala::Predef.`???`().*/
  def m5/*<-example::Methods#m5().*/(x/*<-example::Methods#m5().(x)*/: String/*->scala::Predef.String#*/) = ???/*->scala::Predef.`???`().*/
  def m5/*<-example::Methods#m5(+1).*/(x/*<-example::Methods#m5(+1).(x)*/: Int/*->scala::Int#*/) = ???/*->scala::Predef.`???`().*/
  def m6/*<-example::Methods#m6().*/(x/*<-example::Methods#m6().(x)*/: Int/*->scala::Int#*/) = ???/*->scala::Predef.`???`().*/
  def m6/*<-example::Methods#m6(+1).*/(x/*<-example::Methods#m6(+1).(x)*/: List/*->example::Methods#List#*/[T/*->example::Methods#[T]*/]) = ???/*->scala::Predef.`???`().*/
  def m6/*<-example::Methods#m6(+2).*/(x/*<-example::Methods#m6(+2).(x)*/: scala.List/*->scala::package.List#*/[T/*->example::Methods#[T]*/]) = ???/*->scala::Predef.`???`().*/
  def m7/*<-example::Methods#m7().*/[U/*<-example::Methods#m7().[U]*/: Ordering/*->scala::math::Ordering#*//*->example::Methods#m7().[U]*//*<-example::Methods#m7().(evidence$1)*/](c/*<-example::Methods#m7().(c)*/: Methods/*->example::Methods#*/[T/*->example::Methods#[T]*/], l/*<-example::Methods#m7().(l)*/: List/*->example::Methods#List#*/[U/*->example::Methods#m7().[U]*/]) = ???/*->scala::Predef.`???`().*/
  def `m8()./*<-example::Methods#`m8().`().*/`() = ???/*->scala::Predef.`???`().*/
  class `m9()./*<-example::Methods#`m9().`#*/`
  def m9/*<-example::Methods#m9().*/(x/*<-example::Methods#m9().(x)*/: `m9().`/*->example::Methods#`m9().`#*/) = ???/*->scala::Predef.`???`().*/
  def m10/*<-example::Methods#m10().*/(x/*<-example::Methods#m10().(x)*/: AList/*->example::Methods#AList#*/[T/*->example::Methods#[T]*/]) = ???/*->scala::Predef.`???`().*/
  def m11/*<-example::Methods#m11().*/(x/*<-example::Methods#m11().(x)*/: Predef/*->scala::Predef.*/.type) = ???/*->scala::Predef.`???`().*/
  def m11/*<-example::Methods#m11(+1).*/(x/*<-example::Methods#m11(+1).(x)*/: Example/*->example::Example.*/.type) = ???/*->scala::Predef.`???`().*/
  def m12a/*<-example::Methods#m12a().*/(x/*<-example::Methods#m12a().(x)*/: {}) = ???/*->scala::Predef.`???`().*/
  def m12b/*<-example::Methods#m12b().*/(x/*<-example::Methods#m12b().(x)*/: { val x/*<-local0*/: Int/*->scala::Int#*/ }) = ???/*->scala::Predef.`???`().*/
  def m12c/*<-example::Methods#m12c().*/(x/*<-example::Methods#m12c().(x)*/: { val x/*<-local1*/: Int/*->scala::Int#*/; def y/*<-local2*/: Int/*->scala::Int#*/ }) = ???/*->scala::Predef.`???`().*/
  def m13/*<-example::Methods#m13().*/(x/*<-example::Methods#m13().(x)*/: Int/*->scala::Int#*/ @unchecked/*->scala::unchecked#*/) = ???/*->scala::Predef.`???`().*/
  def m15/*<-example::Methods#m15().*/(x/*<-example::Methods#m15().(x)*/: => Int/*->scala::Int#*/) = ???/*->scala::Predef.`???`().*/
  def m16/*<-example::Methods#m16().*/(x/*<-example::Methods#m16().(x)*/: Int/*->scala::Int#*/*) = ???/*->scala::Predef.`???`().*/
  object m17/*<-example::Methods#m17.*/ { def m/*<-example::Methods#m17.m().*/() = ???/*->scala::Predef.`???`().*/ }
  def m17/*<-example::Methods#m17().*/(a/*<-example::Methods#m17().(a)*/: Int/*->scala::Int#*/) = ???/*->scala::Predef.`???`().*/
  def m17/*<-example::Methods#m17(+1).*/(b/*<-example::Methods#m17(+1).(b)*/: String/*->scala::Predef.String#*/) = ???/*->scala::Predef.`???`().*/
  val m18/*<-example::Methods#m18.*/ = m17/*->example::Methods#m17.*/
  def m18/*<-example::Methods#m18().*/(a/*<-example::Methods#m18().(a)*/: Int/*->scala::Int#*/) = ???/*->scala::Predef.`???`().*/
  def m18/*<-example::Methods#m18(+1).*/(b/*<-example::Methods#m18(+1).(b)*/: String/*->scala::Predef.String#*/) = ???/*->scala::Predef.`???`().*/
  def m19/*<-example::Methods#m19().*/(x/*<-example::Methods#m19().(x)*//*<-example::Methods#m19$default$3().(x)*/: Int/*->scala::Int#*/, y/*<-example::Methods#m19().(y)*//*<-example::Methods#m19$default$3().(y)*/: Int/*->scala::Int#*/ = 2)(z/*<-example::Methods#m19().(z)*/: Int/*->scala::Int#*/ = 3) = ???/*->scala::Predef.`???`().*/
  def m20/*<-example::Methods#m20().*/(a/*<-example::Methods#m20().(a)*/: Int/*->scala::Int#*/) = ???/*->scala::Predef.`???`().*/
  def m20/*<-example::Methods#m20(+1).*/(b/*<-example::Methods#m20(+1).(b)*/: String/*->scala::Predef.String#*/) = ???/*->scala::Predef.`???`().*/
  var m20/*<-example::Methods#m20(+2).*/ = m17/*->example::Methods#m17.*/
  def m21/*<-example::Methods#m21().*/(a/*<-example::Methods#m21().(a)*/: Int/*->scala::Int#*/)[U/*<-example::Methods#m21().[U]*/](b/*<-example::Methods#m21().(b)*/: U/*->example::Methods#m21().[U]*/) = ???/*->scala::Predef.`???`().*/
  def m22/*<-example::Methods#m22().*/[A/*<-example::Methods#m22().[A]*/](a/*<-example::Methods#m22().(a)*/: A/*->example::Methods#m22().[A]*/)[B/*<-example::Methods#m22().[B]*/](b/*<-example::Methods#m22().(b)*/: B/*->example::Methods#m22().[B]*/)(c/*<-example::Methods#m22().(c)*/: Int/*->scala::Int#*/) = ???/*->scala::Predef.`???`().*/
  def m23/*<-example::Methods#m23().*/(x/*<-example::Methods#m23().(x)*/: { def y/*<-local6*/(a/*<-local3*/: Int/*->scala::Int#*/)[U/*<-local4*/](b/*<-local5*/: U/*->local4*/): U/*->local4*/ }) = ???/*->scala::Predef.`???`().*/
  @throws/*->scala::throws#*/[Exception/*->scala::package.Exception#*/] def m24/*<-example::Methods#m24().*/(): Unit/*->scala::Unit#*/ = ()
  @throws/*->scala::throws#*/[java.io.IOException/*->java::io::IOException#*/]("reason") @throws(classOf/*->scala::Predef.classOf().*/[IllegalStateException/*->java::lang::IllegalStateException#*/]) def m25/*<-example::Methods#m25().*/(): Unit/*->scala::Unit#*/ = ()
  @throws/*->scala::throws#*/[Exception/*->scala::package.Exception#*/] def m26/*<-example::Methods#m26().*/(a/*<-example::Methods#m26().(a)*/: Int/*->scala::Int#*/)[U/*<-example::Methods#m26().[U]*/](b/*<-example::Methods#m26().(b)*/: U/*->example::Methods#m26().[U]*/): U/*->example::Methods#m26().[U]*/ = b/*->example::Methods#m26().(b)*/
}

class MethodsThrows/*<-example::MethodsThrows#*/(x/*<-example::MethodsThrows#x.*//*<-example::MethodsThrows#`<init>`().(x)*/: Int/*->scala::Int#*/) {
  @throws/*->scala::throws#*/[Exception/*->scala::package.Exception#*/] def this/*<-example::MethodsThrows#`<init>`(+1).*/(s/*<-example::MethodsThrows#`<init>`(+1).(s)*/: String/*->scala::Predef.String#*/) = this(s/*->example::MethodsThrows#`<init>`(+1).(s)*/.length/*->java::lang::String#length().*/)
}

class MethodsExport/*<-example::MethodsExport#*/(f/*<-example::MethodsExport#f.*//*<-example::MethodsExport#`<init>`().(f)*/: java.util.concurrent.Future/*->java::util::concurrent::Future#*/[Int/*->scala::Int#*/]) {
  export f/*->example::MethodsExport#f.*/.get
}

object MethodsThrower/*<-example::MethodsThrower.*/ {
  @throws/*->scala::throws#*/[java.io.IOException/*->java::io::IOException#*/] @throws/*->scala::throws#*/[IllegalStateException/*->java::lang::IllegalStateException#*/] def t/*<-example::MethodsThrower.t().*/(): Unit/*->scala::Unit#*/ = ()
}

class MethodsExportScala/*<-example::MethodsExportScala#*/ {
  export MethodsThrower/*->example::MethodsThrower.*/.t
}

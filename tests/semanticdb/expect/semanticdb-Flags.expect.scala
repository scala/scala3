package flags

import scala.language/*->scala::language.*/.experimental/*->scala::language.experimental.*/.macros/*->scala::language.experimental.macros.*/

package object p/*<-flags::p::package.*/ {
  private lazy val x/*<-flags::p::package.x.*/ = 1
  protected implicit var y/*<-flags::p::package.y().*/: Int/*->scala::Int#*/ = 2
  def z/*<-flags::p::package.z().*/(pp/*<-flags::p::package.z().(pp)*/: Int/*->scala::Int#*/) = 3
  def m/*<-flags::p::package.m().*/[TT/*<-flags::p::package.m().[TT]*/]: Int/*->scala::Int#*/ = macro ???/*->scala::Predef.`???`().*/
  abstract class C/*<-flags::p::package.C#*/[+T/*<-flags::p::package.C#[T]*/, -U/*<-flags::p::package.C#[U]*/, V/*<-flags::p::package.C#[V]*/](x/*<-flags::p::package.C#x.*//*<-flags::p::package.C#`<init>`().(x)*/: T/*->flags::p::package.C#[T]*/, y/*<-flags::p::package.C#y.*//*<-flags::p::package.C#`<init>`().(y)*/: U/*->flags::p::package.C#[U]*/, z/*<-flags::p::package.C#z.*//*<-flags::p::package.C#`<init>`().(z)*/: V/*->flags::p::package.C#[V]*/) {
    def this/*<-flags::p::package.C#`<init>`(+1).*/() = this(???/*->scala::Predef.`???`().*/, ???/*->scala::Predef.`???`().*/, ???/*->scala::Predef.`???`().*/)
    def this/*<-flags::p::package.C#`<init>`(+2).*/(t/*<-flags::p::package.C#`<init>`(+2).(t)*/: T/*->flags::p::package.C#[T]*/) = this(t/*->flags::p::package.C#`<init>`(+2).(t)*/, ???/*->scala::Predef.`???`().*/, ???/*->scala::Predef.`???`().*/)
    def w/*<-flags::p::package.C#w().*/: Int/*->scala::Int#*/
  }
  type T1/*<-flags::p::package.T1#*/ = Int/*->scala::Int#*/
  type T2/*<-flags::p::package.T2#*/[T/*<-flags::p::package.T2#[T]*/] = S/*->flags::p::package.S#*/[T/*->flags::p::package.T2#[T]*/]
  type U/*<-flags::p::package.U#*/ <: Int/*->scala::Int#*/
  type V/*<-flags::p::package.V#*/ >: Int/*->scala::Int#*/
  case object X/*<-flags::p::package.X.*/
  final class Y/*<-flags::p::package.Y#*/
  sealed trait Z/*<-flags::p::package.Z#*/
  class AA/*<-flags::p::package.AA#*/(x/*<-flags::p::package.AA#x.*//*<-flags::p::package.AA#`<init>`().(x)*/: Int/*->scala::Int#*/, val y/*<-flags::p::package.AA#y.*//*<-flags::p::package.AA#`<init>`().(y)*/: Int/*->scala::Int#*/, var z/*<-flags::p::package.AA#z().*//*<-flags::p::package.AA#`<init>`().(z)*/: Int/*->scala::Int#*/)
  class S/*<-flags::p::package.S#*/[@specialized/*->scala::specialized#*/ T/*<-flags::p::package.S#[T]*/]
  val List/*->scala::package.List.*/(xs1/*<-flags::p::package.xs1.*/) = ???/*->scala::Predef.`???`().*/
  ???/*->scala::Predef.`???`().*/ match { case List/*->scala::package.List.*/(xs2/*<-local0*/) => ???/*->scala::Predef.`???`().*/ }
  ???/*->scala::Predef.`???`().*/ match { case _: List/*->scala::package.List#*/[t/*<-local1*/] => ???/*->scala::Predef.`???`().*/ }
  abstract class O1/*<-flags::p::package.O1#*/ { type OT/*<-flags::p::package.O1#OT#*/; def o1/*<-flags::p::package.O1#o1().*/: Int/*->scala::Int#*/; def o2/*<-flags::p::package.O1#o2().*/: Int/*->scala::Int#*/ = 1; val o3/*<-flags::p::package.O1#o3.*/: Int/*->scala::Int#*/ = 1 }
  class O2/*<-flags::p::package.O2#*/ extends O1/*->flags::p::package.O1#*/ { type OT/*<-flags::p::package.O2#OT#*/ = Int/*->scala::Int#*/; def o1/*<-flags::p::package.O2#o1().*/ = 2; override def o2/*<-flags::p::package.O2#o2().*/ = 3; override val o3/*<-flags::p::package.O2#o3.*/ = 4 }
  extension (s/*<-flags::p::package.ext1().(s)*/: String/*->scala::Predef.String#*/) def ext1/*<-flags::p::package.ext1().*/: Int/*->scala::Int#*/ = 0
  object O4/*<-flags::p::package.O4.*/ { extension (s/*<-flags::p::package.O4.ext2().(s)*/: String/*->scala::Predef.String#*/) def ext2/*<-flags::p::package.O4.ext2().*/: Int/*->scala::Int#*/ = 0 }
  object O5/*<-flags::p::package.O5.*/ { export O4/*->flags::p::package.O4.*/.ext2 }
  class O6/*<-flags::p::package.O6#*/ extends O1/*->flags::p::package.O1#*/ { override type OT/*<-flags::p::package.O6#OT#*/ = String/*->scala::Predef.String#*/; def o1/*<-flags::p::package.O6#o1().*/ = 5 }
  trait O7/*<-flags::p::package.O7#*/ extends O1/*->flags::p::package.O1#*/ { abstract override def o1/*<-flags::p::package.O7#o1().*/ = super.o1/*->flags::p::package.O1#o1().*/ }
  trait O8/*<-flags::p::package.O8#*/[T/*<-flags::p::package.O8#[T]*/] { given ord/*<-flags::p::package.O8#ord.*/: Ordering/*->scala::package.Ordering#*/[T/*->flags::p::package.O8#[T]*/] = compiletime.deferred }
  class O9/*<-flags::p::package.O9#*/ extends O8/*->flags::p::package.O8#*/[Int/*->scala::Int#*/]
  trait Y6/*<-flags::p::package.Y6#*/ { def y/*<-flags::p::package.Y6#y().*/: Int/*->scala::Int#*/ }
  given (using Int/*->scala::Int#*/): Y6/*->flags::p::package.Y6#*/ with { def y/*<-flags::p::package.given_Y6#y().*/ = 1 }
  class C7/*<-flags::p::package.C7#*/(using Int/*->scala::Int#*/)
  val pf/*<-flags::p::package.pf.*/: PartialFunction/*->scala::PartialFunction#*/[Int/*->scala::Int#*/, Int/*->scala::Int#*/] = { case x/*<-local3*/ => x/*->local3*/ }
  trait Foo8/*<-flags::p::package.Foo8#*/ { type T/*<-flags::p::package.Foo8#T#*/; def t/*<-flags::p::package.Foo8#t().*/: T/*->flags::p::package.Foo8#T#*/ }
  def f8/*<-flags::p::package.f8().*/() = { def g/*<-local6*/(x/*<-local4*/: Foo8/*->flags::p::package.Foo8#*/)(y/*<-local5*/: x/*->local4*/.T/*->flags::p::package.Foo8#T#*/ = x/*->local4*/.t/*->flags::p::package.Foo8#t().*/): Int/*->scala::Int#*/ = 1; () }
  def f9/*<-flags::p::package.f9().*/() = { case class L/*<-local11*/(f/*<-local8*/: Foo8/*->flags::p::package.Foo8#*/)(val t/*<-local9*/: f.T); () }
}

package backquoted

object Defs/*<-backquoted::Defs.*/:
  val `a`/*<-backquoted::Defs.a.*/ = 1
  var `b`/*<-backquoted::Defs.b().*/ = 2
  def `c`/*<-backquoted::Defs.c().*/[`T`/*<-backquoted::Defs.c().[T]*/](`pp`/*<-backquoted::Defs.c().(pp)*/: T/*->backquoted::Defs.c().[T]*/): T/*->backquoted::Defs.c().[T]*/ = pp/*->backquoted::Defs.c().(pp)*/
  type `Ty`/*<-backquoted::Defs.Ty#*/ = Int/*->scala::Int#*/
  class `Cls`/*<-backquoted::Defs.Cls#*/(val `f`/*<-backquoted::Defs.Cls#f.*//*<-backquoted::Defs.Cls#`<init>`().(f)*/: Int/*->scala::Int#*/)
  object `Obj`/*<-backquoted::Defs.Obj.*/
  given `gv`/*<-backquoted::Defs.gv.*/: Int/*->scala::Int#*/ = 3
  extension (`x`/*<-backquoted::Defs.ext().(x)*/: Int/*->scala::Int#*/) def `ext`/*<-backquoted::Defs.ext().*/: Int/*->scala::Int#*/ = x/*->backquoted::Defs.ext().(x)*/
  val `x y`/*<-backquoted::Defs.`x y`.*/ = 4
  val `v1`/*<-backquoted::Defs.v1.*/, `v2`/*<-backquoted::Defs.v2.*/ = 5
  val w1/*<-backquoted::Defs.w1.*/, w2/*<-backquoted::Defs.w2.*/ = 6
  def `ends`/*<-backquoted::Defs.ends().*/: Int/*->scala::Int#*/ =
    1
  end `ends`/*->backquoted::Defs.ends().*/

object `Ends`/*<-backquoted::Ends.*/:
  val e/*<-backquoted::Ends.e.*/ = 1
end `Ends`/*->backquoted::Ends.*/

enum Cases/*<-backquoted::Cases#*/:
  case A/*<-backquoted::Cases.A.*/
  case `B`/*<-backquoted::Cases.B.*/
  case `C`/*<-backquoted::Cases.C.*/, D/*<-backquoted::Cases.D.*/
  case E/*<-backquoted::Cases.E.*/, `F`/*<-backquoted::Cases.F.*/
  case `G`/*<-backquoted::Cases.G#*/(`i`/*<-backquoted::Cases.G#i.*//*<-backquoted::Cases.G#`<init>`().(i)*/: Int/*->scala::Int#*/)

object Uses/*<-backquoted::Uses.*/:
  val u1/*<-backquoted::Uses.u1.*/ = Defs/*->backquoted::Defs.*/.`a`/*->backquoted::Defs.a.*/ +/*->scala::Int#`+`(+4).*/ Defs/*->backquoted::Defs.*/.a/*->backquoted::Defs.a.*/
  val u2/*<-backquoted::Uses.u2.*/ = Defs/*->backquoted::Defs.*/.c/*->backquoted::Defs.c().*/(`pp`/*->backquoted::Defs.c().(pp)*/ = 1)
  val u3/*<-backquoted::Uses.u3.*/ = Defs/*->backquoted::Defs.*/.c/*->backquoted::Defs.c().*/(pp/*->backquoted::Defs.c().(pp)*/ = 1)
  val u4/*<-backquoted::Uses.u4.*/ = 1 `max`/*->scala::Int.max().*/ 2

object Exports/*<-backquoted::Exports.*/:
  export Defs/*->backquoted::Defs.*/.{`a`/*->backquoted::Defs.a.*/ => `aa`/*<-backquoted::Exports.aa().*/}

object Patterns/*<-backquoted::Patterns.*/:
  def p1/*<-backquoted::Patterns.p1().*/ = List/*->scala::package.List.*/(42) match
    case List/*->scala::package.List.*/(_, `Rest`/*<-local0*/ @ _*) => Rest/*->local0*/
    case _ => Nil/*->scala::package.Nil.*/
  def p2/*<-backquoted::Patterns.p2().*/ = 42 match
    case `type`/*<-local1*/: Int/*->scala::Int#*/ => `type`/*->local1*/
  val l1/*<-backquoted::Patterns.l1.*/ = List/*->scala::package.List.*/(1).map/*->scala::collection::immutable::List#map().*/(`x`/*<-local2*/ => x/*->local2*/)
  val l2/*<-backquoted::Patterns.l2.*/ = List/*->scala::package.List.*/(1).map/*->scala::collection::immutable::List#map().*/((`y`/*<-local3*/: Int/*->scala::Int#*/) => y/*->local3*/)

object MixedEnds/*<-backquoted::MixedEnds.*/:
  def `q`/*<-backquoted::MixedEnds.q().*/: Int/*->scala::Int#*/ =
    1
  end q/*->backquoted::MixedEnds.q().*/
  def r/*<-backquoted::MixedEnds.r().*/: Int/*->scala::Int#*/ =
    1
  end `r`/*->backquoted::MixedEnds.r().*/

object Generators/*<-backquoted::Generators.*/:
  val g1/*<-backquoted::Generators.g1.*/ = for `z`/*<-local4*/ <- List/*->scala::package.List.*/(1) yield z/*->local4*/
  val g2/*<-backquoted::Generators.g2.*/ = for z/*<-local5*/ <- List/*->scala::package.List.*/(1) yield z/*->local5*/

object MorePatterns/*<-backquoted::MorePatterns.*/:
  def p3/*<-backquoted::MorePatterns.p3().*/(o/*<-backquoted::MorePatterns.p3().(o)*/: Option/*->scala::Option#*/[Int/*->scala::Int#*/]) = o/*->backquoted::MorePatterns.p3().(o)*/ match
    case `s`/*<-local6*/ @ Some/*->scala::Some.*/(_) => s/*->local6*/
    case _ => None/*->scala::None.*/
  def p4/*<-backquoted::MorePatterns.p4().*/[T/*<-backquoted::MorePatterns.p4().[T]*/: scala.reflect.ClassTag/*->backquoted::MorePatterns.p4().[T]*//*->scala::reflect::ClassTag#*//*<-backquoted::MorePatterns.p4().(evidence$1)*/](a/*<-backquoted::MorePatterns.p4().(a)*/: Any/*->scala::Any#*/) = a/*->backquoted::MorePatterns.p4().(a)*/ match
    case `t`/*<-local7*/: T => Some/*->scala::Some.*/(t/*->local7*/)
    case _ => None/*->scala::None.*/
  val l3/*<-backquoted::MorePatterns.l3.*/ = List/*->scala::package.List.*/((1, 2)).map/*->scala::collection::immutable::List#map().*/((`a`/*<-local9*/, `b`/*<-local10*/) => a/*->local9*/ +/*->scala::Int#`+`(+4).*/ b/*->local10*/)
  def cb/*<-backquoted::MorePatterns.cb().*/[T/*<-backquoted::MorePatterns.cb().[T]*/: Ordering/*->scala::package.Ordering#*//*->backquoted::MorePatterns.cb().[T]*/ as `ord`/*<-backquoted::MorePatterns.cb().(ord)*/](x/*<-backquoted::MorePatterns.cb().(x)*/: T/*->backquoted::MorePatterns.cb().[T]*/) = ord/*->backquoted::MorePatterns.cb().(ord)*/.compare/*->scala::math::Ordering#compare().*/(x/*->backquoted::MorePatterns.cb().(x)*/, x/*->backquoted::MorePatterns.cb().(x)*/)
  def cb2/*<-backquoted::MorePatterns.cb2().*/[T/*<-backquoted::MorePatterns.cb2().[T]*/: Ordering/*->scala::package.Ordering#*//*->backquoted::MorePatterns.cb2().[T]*/ as ord/*<-backquoted::MorePatterns.cb2().(ord)*/](x/*<-backquoted::MorePatterns.cb2().(x)*/: T/*->backquoted::MorePatterns.cb2().[T]*/) = ord/*->backquoted::MorePatterns.cb2().(ord)*/.compare/*->scala::math::Ordering#compare().*/(x/*->backquoted::MorePatterns.cb2().(x)*/, x/*->backquoted::MorePatterns.cb2().(x)*/)
  class CB/*<-backquoted::MorePatterns.CB#*/[T/*<-backquoted::MorePatterns.CB#[T]*/: Ordering/*->scala::package.Ordering#*//*->backquoted::MorePatterns.CB#[T]*/ as `ord`/*<-backquoted::MorePatterns.CB#ord.*//*<-backquoted::MorePatterns.CB#`<init>`().(ord)*/](x/*<-backquoted::MorePatterns.CB#x.*//*<-backquoted::MorePatterns.CB#`<init>`().(x)*/: T/*->backquoted::MorePatterns.CB#[T]*/):
    def c/*<-backquoted::MorePatterns.CB#c().*/ = ord/*->backquoted::MorePatterns.CB#ord.*/.compare/*->scala::math::Ordering#compare().*/(x/*->backquoted::MorePatterns.CB#x.*/, x/*->backquoted::MorePatterns.CB#x.*/)
  val `vb`/*<-backquoted::MorePatterns.vb.*/ @ Some(_) = Option/*->scala::Option.*/(1): @unchecked
  val `vc`/*<-backquoted::MorePatterns.vc.*/ @ Some(vd/*<-backquoted::MorePatterns.vd.*/) = Option/*->scala::Option.*/(1): @unchecked

object MoreParams/*<-backquoted::MoreParams.*/:
  val l4/*<-backquoted::MoreParams.l4.*/ = List/*->scala::package.List.*/(1).map/*->scala::collection::immutable::List#map().*/(implicit `n`/*<-local11*/ => n/*->local11*/)
  val l5/*<-backquoted::MoreParams.l5.*/ = List/*->scala::package.List.*/(1).map/*->scala::collection::immutable::List#map().*/(implicit (`m`/*<-local12*/: Int/*->scala::Int#*/) => m/*->local12*/)
  val l6/*<-backquoted::MoreParams.l6.*/ = List/*->scala::package.List.*/(1).map/*->scala::collection::immutable::List#map().*/(implicit k/*<-local13*/ => k/*->local13*/)
  type F/*<-backquoted::MoreParams.F#*/ = (`fa`/*<-backquoted::MoreParams.F#apply().(fa)*/: Int/*->scala::Int#*/, fb/*<-backquoted::MoreParams.F#apply().(fb)*/: Int/*->scala::Int#*/) => Int/*->scala::Int#*/
  type G/*<-backquoted::MoreParams.G#*/ = (ga/*<-backquoted::MoreParams.G#apply().(ga)*/: Int/*->scala::Int#*/, `gb`/*<-backquoted::MoreParams.G#apply().(gb)*/: Int/*->scala::Int#*/) => Int/*->scala::Int#*/

object QuoteBinders/*<-backquoted::QuoteBinders.*/:
  import scala.quoted.*
  def q/*<-backquoted::QuoteBinders.q().*/(e/*<-backquoted::QuoteBinders.q().(e)*/: Expr/*->scala::quoted::Expr#*/[Any/*->scala::Any#*/])(using Quotes/*->scala::quoted::Quotes#*/) = e/*->backquoted::QuoteBinders.q().(e)*/ match
    case '{ type t/*<-local14*/; List/*->scala::package.List.*/.empty/*->scala::collection::immutable::List.empty().*/[`t`/*->local14*/] } => 1
    case '{ type tt/*<-local15*/; List/*->scala::package.List.*/.empty/*->scala::collection::immutable::List.empty().*/[`tt`/*->local15*/] } => 2
    case _ => 0

object Varargs/*<-backquoted::Varargs.*/:
  def v1/*<-backquoted::Varargs.v1().*/ = List/*->scala::package.List.*/(1) match { case List/*->scala::package.List.*/(`xs`/*<-local16*/*) => xs/*->local16*/ }
  def v2/*<-backquoted::Varargs.v2().*/ = List/*->scala::package.List.*/(1) match { case List/*->scala::package.List.*/(ys/*<-local17*/*) => ys/*->local17*/ }

package backquoted

object Defs:
  val `a` = 1
  var `b` = 2
  def `c`[`T`](`pp`: T): T = pp
  type `Ty` = Int
  class `Cls`(val `f`: Int)
  object `Obj`
  given `gv`: Int = 3
  extension (`x`: Int) def `ext`: Int = x
  val `x y` = 4
  val `v1`, `v2` = 5
  val w1, w2 = 6
  def `ends`: Int =
    1
  end `ends`

object `Ends`:
  val e = 1
end `Ends`

enum Cases:
  case A
  case `B`
  case `C`, D
  case E, `F`
  case `G`(`i`: Int)

object Uses:
  val u1 = Defs.`a` + Defs.a
  val u2 = Defs.c(`pp` = 1)
  val u3 = Defs.c(pp = 1)
  val u4 = 1 `max` 2

object Exports:
  export Defs.{`a` => `aa`}

object Patterns:
  def p1 = List(42) match
    case List(_, `Rest` @ _*) => Rest
    case _ => Nil
  def p2 = 42 match
    case `type`: Int => `type`
  val l1 = List(1).map(`x` => x)
  val l2 = List(1).map((`y`: Int) => y)

object MixedEnds:
  def `q`: Int =
    1
  end q
  def r: Int =
    1
  end `r`

object Generators:
  val g1 = for `z` <- List(1) yield z
  val g2 = for z <- List(1) yield z

object MorePatterns:
  def p3(o: Option[Int]) = o match
    case `s` @ Some(_) => s
    case _ => None
  def p4[T: scala.reflect.ClassTag](a: Any) = a match
    case `t`: T => Some(t)
    case _ => None
  val l3 = List((1, 2)).map((`a`, `b`) => a + b)
  def cb[T: Ordering as `ord`](x: T) = ord.compare(x, x)
  def cb2[T: Ordering as ord](x: T) = ord.compare(x, x)
  class CB[T: Ordering as `ord`](x: T):
    def c = ord.compare(x, x)
  val `vb` @ Some(_) = Option(1): @unchecked
  val `vc` @ Some(vd) = Option(1): @unchecked

object MoreParams:
  val l4 = List(1).map(implicit `n` => n)
  val l5 = List(1).map(implicit (`m`: Int) => m)
  val l6 = List(1).map(implicit k => k)
  type F = (`fa`: Int, fb: Int) => Int
  type G = (ga: Int, `gb`: Int) => Int

object QuoteBinders:
  import scala.quoted.*
  def q(e: Expr[Any])(using Quotes) = e match
    case '{ type t; List.empty[`t`] } => 1
    case '{ type tt; List.empty[`tt`] } => 2
    case _ => 0

object Varargs:
  def v1 = List(1) match { case List(`xs`*) => xs }
  def v2 = List(1) match { case List(ys*) => ys }

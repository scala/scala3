import language.experimental.captureChecking
import language.experimental.separationChecking
import scala.deriving.Mirror

// The type of a synthesized mirror has to agree with a mirror type written in
// the source, where `Array[String]` is a read-only array type.
case class Arr(a: Array[String])
case class Dep[T, U <: Array[T]](a: T, b: U)
enum E:
  case A(xs: Array[Int])
  case B

def f(using m: Mirror.ProductOf[Arr] { type MirroredElemTypes = Array[String] *: EmptyTuple }): Int = 1

def test =
  val m1 = summon[Mirror.ProductOf[Arr]]
  val m2 = summon[Mirror.ProductOf[Dep[String, Array[String]]]]
  val m3 = summon[Mirror.SumOf[E]]
  val m4 = summon[Mirror.Of[E.A]]
  val x: m1.MirroredElemTypes = Tuple1(Array("a"))
  val a: Arr = m1.fromProduct(x)
  val d = m2.fromProduct(("a", Array("b")))
  val i = f
  ()

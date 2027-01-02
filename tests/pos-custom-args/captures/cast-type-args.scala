import scala.deriving.Mirror

class Inv[T]
case class F(f: Int => Int)

object Test:
  // Type arguments in the type of a cast are boxed, as in other types
  def f(x: Any) =
    val y: Inv[() => Int] = x.asInstanceOf[Inv[() => Int]]
    y

  def id[T](x: T): T = x
  def h(x: Any) =
    id(x.asInstanceOf[Inv[() => Int]])

  // The mirror is a cast of the companion to a type that
  // refines MirroredElemTypes to (Int => Int) *: EmptyTuple
  val m = summon[Mirror.ProductOf[F]]

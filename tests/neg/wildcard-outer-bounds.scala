// The declared bound `A` belongs to the prefix `other`, not to `this`
class Outer[A]:
  class Co[+T <: A](val x: T)
  class Inv[T <: A](var x: T)
  class Contra[-T >: A](val put: T => Unit)

  def mk(other: Outer[Any]): other.Co[?] = ???

  def co(other: Outer[Any])(xs: List[other.Co[?]]): List[other.Co[A]] = xs // error
  def inv(other: Outer[Any])(xs: List[other.Inv[?]]): List[other.Inv[? <: A]] = xs // error
  def contra(other: Outer[Nothing])(xs: List[other.Contra[?]]): List[other.Contra[A]] = xs // error
  def stable(other: Outer[Any])(x: other.Co[?]): A = x.x // error
  def captured(other: Outer[Any]): A = mk(other).x // error

// Here `o1` is an instance of `Inner`, but not the one whose bounds we look for
class Outer1[A]:
  class Outer2:
    class Inner[+T <: U, +U](val x: T) extends Outer1[Any]
def stable(o1: Outer1[Any]#Outer2#Inner[Nothing, Int])(o2: o1.Outer2)(x: o2.Inner[?, String]): Int = x.x // error
def wild(o1: Outer1[Any]#Outer2#Inner[Nothing, Int])(o2: o1.Outer2)(xs: List[o2.Inner[?, String]]): List[o2.Inner[? <: Int, String]] = xs // error

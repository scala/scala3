class Outer[A]:
  class Co[+T <: A](val x: T)
  class Contra[-T >: A](val put: T => Unit)

  // A class that extends its enclosing class, so that `other` can be an instance of it
  class Nested[+T <: U & A, +U] extends Outer[Any]
  def nested(other: Nested[Nothing, Int])(xs: List[other.Nested[?, A]]): List[other.Nested[A, A]] = xs

object Test:
  def co(o: Outer[String])(xs: List[o.Co[?]]): List[o.Co[String]] = xs
  def stable(o: Outer[String])(x: o.Co[?]): String = x.x
  def contra(o: Outer[String])(xs: List[o.Contra[?]]): List[o.Contra[String]] = xs
  def captured(o: Outer[String])(xs: List[o.Co[?]]): String = xs.head.x

class Outer1[A]:
  class Outer2:
    class Inner[+T <: U, +U](val x: T) extends Outer1[Any]
def stable(o1: Outer1[Any]#Outer2#Inner[Nothing, Int])(o2: o1.Outer2)(x: o2.Inner[?, String]): String = x.x
def wild(o1: Outer1[Any]#Outer2#Inner[Nothing, Int])(o2: o1.Outer2)(xs: List[o2.Inner[?, String]]): List[o2.Inner[String, String]] = xs

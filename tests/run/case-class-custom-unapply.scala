case class X(a: Int, b: Int)
object X:
  def unapply(x: X): X = X(0, 0)

case class Y(a: Int, b: Int):
  def _1: Int = 0
  def _2: Int = 0

object Test:
  def main(args: Array[String]): Unit =
    val x = X(1, 2)
     x match
       case X(a, b) => println(a + b)

     val y = Y(1, 2)
     y match
       case Y(a, b) => println(a + b)

// A SAM expansion passes no arguments to a trait, so a trait taking
// varargs is not a SAM type (an abstract class is, see tests/run/i15855.scala).
trait F[R](args: R*):
  def apply(): R

val f: F[Int] = () => 2 // error

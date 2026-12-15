// A trait taking only varargs is a SAM type, like a class taking only varargs.
// Since a lambda cannot pass the (empty) varargs to the trait, the SAM closure
// is expanded to an anonymous class.
trait F[R](val args: R*):
  def apply(): R

abstract class G[R](val args: R*):
  def apply(): R

@main def Test =
  val f: F[Int] = () => 2
  assert(f() == 2 && f.args.isEmpty)
  val g: G[Int] = () => 3
  assert(g() == 3 && g.args.isEmpty)

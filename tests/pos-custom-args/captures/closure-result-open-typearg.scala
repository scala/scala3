import language.experimental.captureChecking
import language.experimental.separationChecking
import scala.reflect.ClassTag

// The expected result type of a closure is propagated into the closure even if
// it contains capture set variables in an inferred type argument, provided it
// has a root capability at the top.
def fun[A](body: () => Array[A]): Unit = ()
def byName[A](body: => Array[A]): Array[A] = body
def mk[A](xs: A*): Array[A]^ = ???
def mkRd[A](xs: A*): Array[A] = ???

def test[A: ClassTag](xs: A*) =
  fun(() => mkRd(xs*))
  fun(() => mk(xs*))
  fun(() => (mk(xs*): Array[A]))
  fun[A](() => mk(xs*))
  val a = byName(Array(xs*))
  val b = byName(mk(xs*))
  val _: Array[A] = a

import language.experimental.captureChecking
import caps.unsafe.untrackedCaptures

trait Base extends caps.Pure

class Acc(@untrackedCaptures p: Int => Unit) extends Base:
  def run(x: Int): Unit = p(x)

class Plain(p: Int => Unit) extends Base // error

def test(f: Int => Unit) =
  val a = new Acc(f) {} // ok, the argument is passed to an untracked parameter
  val b = new Acc(f):
    def twice(x: Int) = { f(x); f(x) } // error // error: the class body still captures f
  ()

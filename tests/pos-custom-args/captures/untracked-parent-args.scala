import language.experimental.captureChecking
import caps.unsafe.untrackedCaptures
import scala.annotation.constructorOnly

// An argument of a parent constructor call that is passed to an @untrackedCaptures
// or @constructorOnly parameter is not captured by the class instance.

trait Base extends caps.Pure

class Acc(@untrackedCaptures p: Int => Unit) extends Base:
  def run(x: Int): Unit = p(x)

class Init(@constructorOnly p: Int => Int) extends Base:
  val x = p(1)

class Holder(x: AnyRef^)

def test(f: Int => Unit, g: Int => Int) =
  val a = new Acc(f):
    override def run(x: Int) = super.run(x + 1)
  val b = new Init(g) {}
  class Named(@untrackedCaptures q: Int => Unit) extends Acc(q)
  a.run(1)
  // A constructor call nested in a parent argument also does not charge
  // its untracked arguments to the class.
  class Nested extends Holder(new Acc(f))
  val n: Nested^{} = Nested()

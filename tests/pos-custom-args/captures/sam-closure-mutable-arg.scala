import language.experimental.captureChecking
import language.experimental.separationChecking

class Baz extends caps.Mutable:
  var size: Int = 60

extension [A](x: A)
  def matchWith[B](f: PartialFunction[A, B]): B = f(x)

// The type of a closure implementing a SAM type is inferred, so its
// argument type can be an exclusive or a read-only `Baz`.
def test =
  val b = new Baz
  val r1 = b.matchWith { case y => y.size }
  val c: Baz = new Baz
  val r2 = c.matchWith { case y => y.size }

// The refinement of a refined SAM type is taken into account
trait B:
  type Impl
  def fromString(s: String): Impl

val b: B { type Impl = Int } = _.toInt

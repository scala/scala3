import language.experimental.captureChecking
import language.experimental.separationChecking

// The inline accessors of the private variable `y` and of the private
// update method `reset` are update methods.
class C[T](private val x: T) extends caps.Mutable:
  private var y: T = compiletime.uninitialized
  private update def reset(): Unit = y = x

  update inline def set1(z: T): T =
    y = z
    y

  update inline def set2[U](c: C[U]^): U =
    c.y = c.x
    c.y

  update inline def reset1(): Unit = reset()

def test =
  val c = new C(2)
  val d = new C("a")
  c.set1(3)
  c.set2(d)
  c.reset1()

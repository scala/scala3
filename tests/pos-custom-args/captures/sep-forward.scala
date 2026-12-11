import language.experimental.captureChecking
import language.experimental.separationChecking

// A forward reference to a method that uses a capability hidden by a definition
// preceding that method should not be a separation failure. The forward reference
// accesses nothing that the method body does not already access directly.

def test(io: Object^) =
  val arr: Array[Int]^ = new Array[Int](10)
  def f(): Unit = g()
  def g(): Unit = arr(0) = 1
  f()

class C(io: Object^): // forward reference to a class member
  val arr: Array[Int]^ = new Array[Int](10)
  def f(): Unit = g()
  def g(): Unit = arr(0) = 1

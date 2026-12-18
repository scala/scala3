import language.experimental.captureChecking
import language.experimental.separationChecking

// Recursive calls and forward references are separation failures if they
// access a capability hidden by a definition that does not precede the
// called method, but is local to the calling method or block.

def test(io: Object^) =
  val arr: Array[Int]^ = new Array[Int](10)
  def f(): Unit =
    val a: Array[Int]^ = arr
    a(0) = 1
    g()   // error: a hides arr
    a(1) = 2
  def g(): Unit = arr(0) = 1
  def go(x: Int): Unit =
    val a: Array[Int]^ = arr
    a(0) = 1
    go(x + 1)   // error: a hides arr
    a(1) = 2
  {
    val b: Array[Int]^ = arr
    b(0) = 1
    g()   // error: b hides arr
    b(1) = 2
  }

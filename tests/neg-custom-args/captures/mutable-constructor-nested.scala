import language.experimental.captureChecking
import language.experimental.separationChecking

// Unlike its constructor, a read-only method of a Mutable class
// cannot access exclusive capabilities.
object outer:
  class A extends caps.Mutable:
    var x = 0
    update def inc() = x += 1
  val a: A^ = A()

  class B extends caps.Mutable:
    var y = 0
    a.inc()
    def bad() = a.inc() // error
    update def ok() = a.inc()
    lazy val z = { a.inc(); 1 } // error

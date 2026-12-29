import language.experimental.captureChecking
import language.experimental.separationChecking

// The constructor of a Mutable class can access exclusive capabilities,
// also if the class is nested in an object.
object outer:
  class A extends caps.Mutable:
    var x = 0
    update def inc() = x += 1
  val a: A^ = A()

  class B extends caps.Mutable:
    var y = 0
    a.inc()

  class C:
    o.v = 1

  object o extends caps.Mutable:
    var v: Int = 0
    new C

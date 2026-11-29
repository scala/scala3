// A closure passed to a trait parameter becomes the body of a getter
// forwarder in Mixin; its owner must be changed from the constructor.
trait A(val f: Int => Int)
trait B(g: Int => Int):
  def h(x: Int) = g(x)

class C extends A(x => x + 1), B(_ * 2)

@main def Test =
  val c = C()
  assert(c.f(1) == 2)
  assert(c.h(3) == 6)

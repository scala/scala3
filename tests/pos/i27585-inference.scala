// The types inferred when an intersection containing a union is compared with a union
// containing type variables, see i27585.scala

trait A
trait B
trait C
trait K

class Inv[X]

def g[X](x: X | C): Inv[X] = ???
def g2[X, Y](x: (X | C) | Y): Inv[(X, Y)] = ???
def g3[X <: A](x: X | B | C): Inv[X] = ???
def n[X](x: X | Null): Inv[X] = ???

def test[T](x: T & (A | B), y: T & (A | B | C)) =
  val r1 = g(x)
  val _: Inv[T & A | T & B] = r1
  val r2 = g2(x)
  val _: Inv[(T & A | T & B, Nothing)] = r2
  val r3 = g3(x)
  val _: Inv[T & A] = r3
  val r4 = g(y)
  val _: Inv[T & A | T & B | T & C] = r4
  val r5 = g3(y)
  val _: Inv[T & A] = r5

def concrete(x: K & (A | B)) =
  val r = n(x)
  val _: Inv[K & A | K & B] = r

import language.experimental.captureChecking

class C
class D
trait T[X]

def test(a: C^): Unit =
  given g1: C^ = ???
  given D^{a} = ???
  given g2: T[C^]^{a} = ???
  given g3: C^ => D^{a} = ???
  given g4: [X] => T[X]^ = ???
  given g5: (x: C^{a}) => D^{x} = ???
  val x1: C^ = summon[C^]
  val x2: D^{a} = summon[D^{a}]
  val x3: T[C^]^{a} = summon[T[C^]^{a}]

infix type ^[A, B] = (A, B)

def test2 =
  given g: C ^ D = ???  // `^` followed by a type is still an infix type operator
  val x: (C, D) = summon[C ^ D]

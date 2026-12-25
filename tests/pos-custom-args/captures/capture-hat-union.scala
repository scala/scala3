import language.experimental.captureChecking

trait C
trait D

def test(a: C^) =
  val t1: (C^ | Int) = ???
  val t2: C^ | Int = ???
  val t3: (C^ & D) = ???
  val t4: List[C^ | D^] = ???
  val t5: C^{a} | D^ & C^ = ???
  given g1: C^ | Int = ???
  given g2: C^ & D = ???
  val x: C^ | Int = g1
  val y: C^ = g2

infix type ^[A, B] = (A, B)

def test2 =
  val x: C ^ D | Int = ???  // `^` followed by a type is still an infix type operator
  val y: (C, D) | Int = x

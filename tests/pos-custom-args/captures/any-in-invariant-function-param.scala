import language.experimental.captureChecking

class C
class Box[T]

// A `^` in a function parameter type stays the universal `any`,
// also if the function type is itself at an invariant position
def test =
  val b1: Box[C^ -> Unit] = new Box[C^ -> Unit]
  val b2 = new Box[C^ -> Unit]
  val b3: Box[C^ -> Unit] = b2
  val b4: Box[C^ => Unit] = new Box[C^ => Unit]
  val b5: Box[(x: C^) -> Unit] = new Box[(x: C^) -> Unit]

def test2(b6: Box[C^ -> Unit]) =
  val b7: Box[C^ -> Unit] = b6

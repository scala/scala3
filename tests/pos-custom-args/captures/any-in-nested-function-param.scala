import language.experimental.captureChecking

class C
class Box[T]

// An `any` under a function parameter type belongs to that function type,
// so such types can be passed as explicit type arguments
def test =
  val b1: Box[Box[C^] -> Unit] = new Box[Box[C^] -> Unit]
  val b2: Box[(C^ -> Unit) -> Unit] = new Box[(C^ -> Unit) -> Unit]

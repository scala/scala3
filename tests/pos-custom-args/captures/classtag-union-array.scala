import language.experimental.captureChecking
import language.experimental.separationChecking

// The type argument of the synthesized ClassTag is inferred. It needs a capture set
// variable so that it can match the capture set of the element type.
def test =
  val x = Array(Array(1), List(1))
  ()

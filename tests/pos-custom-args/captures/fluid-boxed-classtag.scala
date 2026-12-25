import language.experimental.captureChecking
import language.experimental.separationChecking

// The synthesized ClassTag for the inner arrays has a fluid capture set,
// which must conform to the boxed capture set of the expected type argument.
def test =
  val xs = Array(Array(1))
  val ys = Array(Array("a"), Array("b"))
  ()

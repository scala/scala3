import language.experimental.captureChecking
import language.experimental.separationChecking

// Under strict mutability the element type of a nested array is a capability,
// so the bound of Predef.refArrayOps must admit impure element types.
def test =
  val v = Array(Array(1, 2), Array(3, 4))
  val t = v.transpose
  val n = v.map(_.length).sum
  ()

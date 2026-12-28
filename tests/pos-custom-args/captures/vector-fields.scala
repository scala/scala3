import language.experimental.separationChecking

// The array in which a vector stores its first elements is not tracked
class C:
  val v = Vector.empty[Int]
  val w = Vector(1, 2)

def test(xs: List[Int]) =
  xs.foldLeft(Vector.empty[Int], 0):
    case ((acc, n), x) => (acc :+ x, n + 1)

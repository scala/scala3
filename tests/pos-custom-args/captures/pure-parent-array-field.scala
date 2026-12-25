import language.experimental.captureChecking
import language.experimental.separationChecking
import scala.collection.mutable.HashMap

// `HashMap` is a pure class with an array field. The field should not make
// instances of subclasses capture a root capability.
class Top extends HashMap[Int, String]

def test =
  class Loc extends HashMap[Int, String]
  val a = new Top
  val b = new Loc
  val c = new HashMap[Int, String] {}
  val _: Top^{} = a
  val _: Loc^{} = b
  val _: HashMap[Int, String]^{} = c
  a(1) = "a"
  b(1) = "b"
  c(1) = "c"

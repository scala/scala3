import language.experimental.captureChecking

type Second[T <: Tuple] = T match
  case h *: h2 *: t => h2

def second[T <: Tuple](x: T): Second[T] = ???

class Cap extends caps.SharedCapability
class Logger(c: Cap)

// The capture set of a part bound to a pattern variable is not dropped
def test(c: Cap) =
  val z = ("a", Logger(c), 1)
  val s = second(z)
  val s1: Logger = s // error

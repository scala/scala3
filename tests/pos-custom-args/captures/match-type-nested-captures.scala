import language.experimental.captureChecking

// Capture sets in nested parts of the scrutinee do not block match type reduction.
// The inferred type of `z` is `String *: ((Int *: EmptyTuple)^?)`.
type Second[T <: Tuple] = T match
  case h *: h2 *: t => h2

def second[T <: Tuple](x: T): Second[T] = ???

def test =
  val z = "a" *: 1 *: EmptyTuple
  val s: Int = second(z)

  val z2 = ("a", "b") *: (1, 2) *: EmptyTuple
  val w = z2.zip(("c", 3))
  val w2: ((String, String), String) *: ((Int, Int), Int) *: EmptyTuple = w

  val addr = (city = "Lausanne", zipCode = 1003)
  val addr2 = (city = "Pully", zipCode = 1009)
  val addr3 = addr.zip(addr2)
  val addr4 = addr3.zip("Preverenges", 1028)

// Capture sets of the parts bound to pattern variables are kept
class Cap extends caps.SharedCapability
class Logger(c: Cap)

def test2(c: Cap) =
  val z = ("a", Logger(c), 1)
  val s = second(z)
  val s1: Logger^{c} = s

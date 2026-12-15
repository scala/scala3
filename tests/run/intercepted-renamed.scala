// Intercepted methods of `Any` must be rewritten also when they are
// referred to through a renaming import.
object O:
  import this.{## as myHash, != as notEq}
  def hash: Int = myHash
  def different(x: Any): Boolean = notEq(x)

object P
import P.{## as hh}

@main def Test =
  assert(O.hash == O.##)
  assert(O.different(P))
  assert(!O.different(O))
  assert(hh == P.##)

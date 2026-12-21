package p

class File
class IO extends caps.SharedCapability

// An object with a field that captures `any` is a capability. That must
// also hold when the object is read from TASTy.
object M:
  val f: File^ = File()

// The capture set of `N` consists of its declared uses and the `any` implied
// by its field.
object N uses M:
  val f: File^ = File()

object Env:
  given io: (IO^) = IO()

object User uses Env:
  import Env.given
  def use(s: String)(using IO^): String = s
  def sneaky(s: String): String = use(s)

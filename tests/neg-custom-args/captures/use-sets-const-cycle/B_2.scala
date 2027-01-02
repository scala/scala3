package q
import p.*
import caps.*

// Previously stack-overflowed in `CaptureSet.tryForceEmpty` because `A` and `B`
// have mutually recursive `Const` capture sets once unpickled from A_1.tasty.
object PureObj extends Pure:
  def ok(): Int = A.f()
  def bad(): Int = C.f() // error

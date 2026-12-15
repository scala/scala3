package r
import language.experimental.captureChecking
import p.*
import q.*

// Re-consumed under capture checking after passing through non-CC B_2:
// verifies `caps.fresh` did not leak into the non-dependent `Function0` parent.
def useBackInCC() =
  val i1 = liftedInvFresh()
  val _: Ref = i1.x
  val i2 = liftedFunFresh()
  val _: () => Int = i2.x
  val (i3, fn3) = liftedOuterInnerFresh()
  val _: Ref = i3.x
  val _: Ref = fn3()

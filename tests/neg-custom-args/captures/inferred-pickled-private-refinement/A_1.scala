package p
import caps.*

// `PrivBox2(r1, r2)` has inferred type `PrivBox2 { val m1: File^{r1}; val m2: File^{r2} }^{r1, r2}`.
// Since `m1` and `m2` are private parameters, those refinements cannot be pickled.
class PrivRefHolder(val r1: File^, val r2: File^) extends Mutable:
  // OK: covariant position, so widening to `PrivBox2^{r1, r2}` is sound.
  val pb = PrivBox2(r1, r2)
  // Error: `var` is invariant, so widening lets callers assign `PrivBox2(h.r2, h.r1)`.
  var pbVar = PrivBox2(r1, r2) // error
  // Error: `Box` is invariant, so widening to `Box[PrivBox2^{r1, r2}]` lets callers
  // swap `r1` and `r2` via `h.box.x = PrivBox2(h.r2, h.r1)` while `get1` expects `File^{r1}`.
  val box = Box(PrivBox2(r1, r2)) // error
  update def get1: File^{r1} = box.x.get1

object PrivFnTest:
  // Error: `Box` is invariant, so `PrivBoxFn { val m: () ->{caps.any} File^{r1} }` cannot be widened.
  def holder(r1: File^) = // error
    Box(PrivBoxFn(??? : () ->{caps.any} File^{r1}))

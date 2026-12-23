package p
import caps.*

class Ref extends Mutable:
  var x = 0

class Holder extends Mutable:
  var field: Ref^ = Ref()
  update def getOwn() = field

object O:
  def getFrom(h: Holder^) = h.field
  def mkFresh() = Ref()
  // The inferred type is `() -> Ref^{fresh}`. The result capability must be
  // pickled as `caps.fresh`, not as `caps.any`.
  val mkFreshFun = () => Ref()

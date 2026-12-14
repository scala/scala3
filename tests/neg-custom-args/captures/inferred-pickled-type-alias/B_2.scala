package q
import p.*

def test(r: Ref^) =
  val h = A.mkInferred(r)
  val x: h.T = r
  val y: Ref^{r} = x
  val z: Ref^{} = x // error

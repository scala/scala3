package p
import caps.*

class Ref extends Mutable:
  var x = 0

trait HasT:
  type T

object A:
  def mk(r: Ref^): HasT { type T = Ref^{r} } = new HasT { type T = Ref^{r} }
  def mkInferred(r: Ref^) = mk(r)

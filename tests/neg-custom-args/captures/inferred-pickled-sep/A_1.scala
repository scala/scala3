package p
import caps.*

class Ref extends Mutable:
  var x = 0
  def get: Int = x
  update def put(v: Int): Unit = x = v

class Holder extends Mutable:
  var field: Ref^ = Ref()
  update def getOwn() = field
  def getOwnRO() = field

object O:
  def getFrom(h: Holder^) = h.field
  def mkFresh() = Ref()
  val mkFreshFun = () => Ref()

package p
import caps.{Mutable, ExclusiveCapability}

class Ref extends Mutable:
  var x = 0
  def get: Int = x
  update def put(y: Int): Unit = x = y

class Counter extends ExclusiveCapability:
  private val count = Ref()
  val incr = () => count.put(count.get + 1)
  val decr = () => count.put(count.get - 1)
  val read = () => count.get

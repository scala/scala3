package p
import caps.{Mutable, ExclusiveCapability}

class Ref extends Mutable:
  var x = 0
  def get: Int = x
  update def put(y: Int): Unit = x = y

class Counter extends ExclusiveCapability:
  val count = Ref()
  val blockCount = { val tmp = Ref(); tmp }
  lazy val lazyCount = Ref()
  val incr = () => count.put(count.get + 1)
  val read = () => count.get

class Holder extends Mutable:
  var field: Ref^ = Ref()
  val alias = field
  val roAlias = () => field.get

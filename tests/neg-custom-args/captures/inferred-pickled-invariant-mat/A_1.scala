package p
import caps.*

class Outer extends Mutable:
  val box = Box(File())
  // Foreign LocalCap (owned by `box`) in invariant position cannot be pickled as `caps.any`.
  val box2 = box // error
  def getBox() = box // error
  var varBox = box // error

  // Own LocalCap is fine: unpickling creates a fresh LocalCap owned by `mkBox` / `v`.
  def mkBox() =
    val b = Box(File())
    b
  var v = File()

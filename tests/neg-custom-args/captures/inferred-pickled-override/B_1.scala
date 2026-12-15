package p
import caps.*

class SubJoint(a0: IOFile^) extends Base(a0):
  override def fn() = () => a.read()
  override val v = () => a.read()
  override def inv() = ???

package p
import caps.ExclusiveCapability

class File extends ExclusiveCapability
class Holder(val a: File^)

class C(val a: File^, val b: File^):
  private val p = a
  private val p2 = p
  val f = () => p2

class C2(val f: File^, val other: File^):
  private val privHolder = Holder(f)
  val g = () => privHolder.a

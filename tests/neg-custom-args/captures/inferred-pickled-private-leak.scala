package p
import caps.{ExclusiveCapability, Mutable}

class File extends ExclusiveCapability
class Box[T](var x: T) extends Mutable
class Holder(val a: File^)

class C extends ExclusiveCapability:
  private val f: File^ = new File
  val b = Box(f) // error: refers to private value f

  private val privHolder = Holder(f)
  val b2 = Box(privHolder.a) // error: refers to private value privHolder

  // Same access boundary: private class inside C may refer to C's private val
  private class Inner extends ExclusiveCapability:
    val ok = Box(f)

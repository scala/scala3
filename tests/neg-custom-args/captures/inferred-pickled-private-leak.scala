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

class CParam(private val f: File^) extends ExclusiveCapability:
  val b = Box(f) // error: refers to private value f

class Ref extends Mutable:
  var x = 0

class MutC extends Mutable:
  private val f: Ref^ = Ref()
  var y = f // error: mutable var is invariant, cannot widen private f to MutC.this

class PrivBox2(m1: Ref^, m2: Ref^):
  def get1: Ref^{m1} = m1
  def get2: Ref^{m2} = m2

class PrivRefHolder(val r1: Ref^, val r2: Ref^) extends Mutable:
  val box = Box(PrivBox2(r1, r2)) // error: refines private parameter in non-covariant position
  update def get1: Ref^{r1} = box.x.get1

class PrivBoxFn(m: () => Ref^):
  def get: () ->{m} Ref^ = m

object PrivFnTest:
  def holder(r1: Ref^) = // error: refines private parameter in non-covariant position
    Box(PrivBoxFn(??? : () ->{caps.any} Ref^{r1}))

class BoxProj[X]:
  class Inner:
    def get: X = ???
    def set(x: X): Unit = ()

class TypeProjLeak extends Mutable:
  private val f: Ref^ = Ref()
  def mkBox[X](x: X): BoxProj[X]#Inner = ???
  val leaked = mkBox(f) // error: refers to private value f inside NamedType prefix

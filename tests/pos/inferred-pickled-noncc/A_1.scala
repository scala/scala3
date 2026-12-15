package p
import language.experimental.captureChecking
import language.experimental.separationChecking
import caps.*

class File
class Ref extends Mutable:
  var x = 0
  def get: Int = x
  update def put(y: Int): Unit = x = y

class Counter extends ExclusiveCapability:
  private val count = Ref()
  val incr = () => count.put(count.get + 1)
  val read = () => count.get

class PrivBox(m: File^)
class PubBox(val a: File^, val b: File^)
class Holder(val f1: File^, val f2: File^):
  val priv = PrivBox(f1)
  val pub = PubBox(f1, f2)

class Inv[X](val x: X)

object O:
  def mk1(io: File^) = Some((f: File^{io}) => ())
  val l = List([C^] => (f: File^{C}) => f)
  def mkInvFresh() = () => Inv(Ref())
  def mkFunFresh() = () =>
    val r = Ref()
    Inv(() => r.get)
  def mkOuterAndInnerFresh() = () =>
    val r = Ref()
    (Inv(r), () => Ref())

class Outer(val a: File^, val b: File^, val c: File^):
  trait Base1:
    self: Base1^{a, b} =>
  trait Base2:
    self: Base2^{a, c} =>
  open class Sub extends Base1, Base2:
    val x = () => a

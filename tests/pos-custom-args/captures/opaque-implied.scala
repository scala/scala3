import language.experimental.separationChecking
import caps.Mutable

// Opaque types are seen from the outside when capture sets implied by capability classes
// are added to signatures. So an opaque type is a capability only if its bound is one.

class Ref extends Mutable:
  private var x = 0
  update def set(y: Int): Unit = x = y
  def get: Int = x

object Lib:
  opaque type Handle = Ref
  opaque type BoundedHandle <: Ref = Ref
  def make(): Handle^ = Ref()
  def read(h: Handle): Int = h.get
  def write(h: Handle^): Unit = h.set(1)
  def makeBounded(): BoundedHandle^ = Ref()

def test1(h: Lib.Handle) = Lib.read(h)
def test2(h: Lib.Handle^) = Lib.write(h)
def test3(h: Lib.BoundedHandle^) = h.set(1)

// IArray is an opaque alias of Array, which is a capability under separation checking
class C:
  val a: IArray[Int] = IArray(1, 2, 3)
  val b = IArray.from(List(1))
  def c: Int = a.length + b.filter(_ > 0).length

def test4(c: C): C = c
def test5(a: IArray[Int]): IArray[Int] = a.filter(_ > 0)
def test6: IArray[Int] = IArray.unsafeFromArray(Array(1, 2))

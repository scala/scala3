import language.experimental.separationChecking
import caps.Mutable

class Ref extends Mutable:
  private var x = 0
  update def set(y: Int): Unit = x = y

object Lib:
  opaque type Handle = Ref
  opaque type BoundedHandle <: Ref = Ref
  def make(): Handle = Ref() // error, Handle is not a capability when seen from the outside
  def write(h: Handle): Unit = h.set(1) // error
  def make2(): Handle^ = Ref() // ok

def test1(): Lib.Handle = Lib.make2() // error
def test2(h: Lib.BoundedHandle) = h.set(1) // error, BoundedHandle is read-only

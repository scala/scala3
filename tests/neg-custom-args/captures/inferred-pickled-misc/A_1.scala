package p
import caps.*

class File
class Ctrl extends Control
class Ref extends Mutable:
  var x = 0
  def get: Int = x
  update def put(v: Int): Unit = x = v

object O:
  def mkCtrl(c: Ctrl) = () => c
  def mkExcept(f: File^{any.except[Control]}) = () => f
  def mkRO(r: Ref^) = () => r.get
  def mkClassifiedAny() = ??? : Object^{any.only[Control]}
  def takeByName(f: (=> Int) => Int) = f
  def byNameCapture(io: File^) = (f: (->{io} Int) -> Int) => f(42)

package p
import caps.*

class File extends Mutable:
  var closed = false
  def read(): Int =
    if closed then throw new RuntimeException("USE AFTER CLOSE")
    42

class Inv[X](val x: X)

def id(x: File^): File^{x} = x
// Inferred type `Inv[File^{x}]`.
def mkInv(x: File^) = Inv(x)

class MaybeHost(val a: File^) extends Mutable:
  // `id(a)` is not a path, so `mkInv(id(a))` has type `Inv[File^{a?}]` and `.x` has
  // inferred type `File^{a?}`. Both `cov` and `inv` widen `a?` to `a` for pickling.
  val cov = mkInv(id(a)).x
  var inv = mkInv(id(a)).x

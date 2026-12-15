package p
import caps.*

class File extends ExclusiveCapability
class Ref extends Mutable:
  var x = 0
  def get: Int = x

class Inv[X](val x: X)

object O:
  // Wildcard TypeBounds in invariant type constructor is covariant in upper bound
  def okWild() =
    val l = Ref()
    val b: Inv[? <: Ref^{l}] = Inv(l)
    b

  // Non-covariant fresh inside function result needs dependent function preservation
  def mkInvFresh() = () => Inv(Ref())

  // By-name parameter inside OrType (tests reifyByName without relying on top-level orig)
  def byNameOrInt(b: Boolean, f: (=> Int) => Int) = if b then f else 0

  // Varargs inside inline def must not wrap <repeated>[T] in @inferred
  inline def mkList(f: File^) = List(f)

  // Local class with named self inside non-inline method should not be materialized
  def localSelf(f: File^) =
    class L:
      self =>
      val g = () => f
    new L

class OuterPrivObj extends Mutable:
  private object PrivCap extends Mutable:
    var x = 0
    update def bump(): Unit = x += 1
  val pubPrivObj = () => PrivCap.bump()

class OpaqueNamedSelf(f: File^):
  self =>
  opaque type T = Int
  val g = () => f

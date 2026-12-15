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
  // without leaking `caps.fresh` into the non-dependent `Function0` parent
  def mkInvFresh() = () => Inv(Ref())
  def mkFunFresh() = () =>
    val r = Ref()
    Inv(() => r.get)
  def mkDepFresh() = (x: Ref^) => (x, Inv(Ref()))
  def mkPolyFresh() = [T] => (x: T) => (x, Inv(Ref()))
  def mkContraPoly() = (f: [C^] => (x: File^{C}) => Unit) => ()
  def mkOuterAndInnerFresh() = () =>
    val r = Ref()
    (Inv(r), () => Ref())

  // Mix an explicit singleton refinement on a param accessor with a CC-synthesized one
  class PubRef(val a: File^, val b: File^)
  type MyPubRef = PubRef
  def explicitAndCCRef(f: File^, e: PubRef { val a: f.type }) =
    val local = File()
    (e, PubRef(local, f))
  def mkAliasRefRaw(x: File^): MyPubRef { val a: x.type } = ???
  def mkAliasRef(x: File^) = mkAliasRefRaw(x)
  def explicitAndCCRefDistinct(f: File^, g: File^, e: PubRef { val a: f.type }) =
    (e, PubRef(g, f))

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
    object Nested extends Mutable:
      var y = 0
      update def inc(): Unit = y += 1
  val pubPrivObj = () => PrivCap.bump()
  val pubNested = () => PrivCap.Nested.inc()

class OpaqueNamedSelf(f: File^):
  self =>
  opaque type T = Int
  val g = () => f

class BoxProj[X]:
  class Inner:
    def get: X = ???
    def set(x: X): Unit = ()

object ProjTest:
  def mkBox[X](x: X): BoxProj[X]#Inner = ???
  def mkInner(r: Ref^) = mkBox(r)

class DefaultArgCap(val f: File^):
  def foo(g: () ->{f} File^{f} = () => f) = g

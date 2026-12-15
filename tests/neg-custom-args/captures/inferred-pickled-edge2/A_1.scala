package p
import caps.*

class IO extends SharedCapability, Classifier
class IOFile extends IO:
  def read(): Int = 42

class Uncl extends ExclusiveCapability:
  def use(): Unit = ()

class Ref extends Mutable:
  var x = 0
  def get: Int = x

class Box[T](var x: T) extends Mutable

class Inv[T](val x: T):
  def set(v: T): Unit = ()

object O:
  // Local invariant val inside inline / transparent inline methods must not
  // falsely fail materialization with an unpicklable invariant error.
  inline def okInline(): Unit =
    val b = Box(Ref())
    val b2 = b
    ()

  transparent inline def okTransInline(f: IOFile^) =
    val b = Box(Ref())
    val b2 = b
    f

  // Widening a local or non-cap-object private capability preserves classifiers and `.rd`.
  def mkClassifiedLocal() =
    val f = IOFile()
    () => f.read()

  private type PrivIO^ <: CapSet^{caps.any.only[IO]}
  private val privIO: IOFile^{PrivIO} = ???
  def mkClassifiedPriv() = () => privIO.read()

  def mkLocalRO() =
    val r: Ref^{caps.any.rd} = ???
    () => r.get

  // Private / local TypeRef capset aliases and bounded abstract capsets.
  def mkLocalAliasCov(f: IOFile^) =
    type LocalC^ = CapSet^{f}
    val g: () ->{LocalC} Int = () => f.read()
    g

  def mkLocalAliasInv(f: IOFile^) =
    type LocalC^ = CapSet^{f}
    val b: Inv[IOFile^{LocalC}] = Inv(f)
    b

  // Collapsing `caps.any` with sibling refs yields clean `@retainsCap`.
  def mkAnyWithSibling(f: IOFile^) =
    val local = Uncl()
    () =>
      local.use()
      f.read()

  // Singleton param accessor refined with a local alias must not leak the local symbol.
  class SingBox[S <: Singleton](val x: S)
  def mkSingBox(f: IOFile^) =
    val local: f.type = f
    SingBox[f.type](local)

class PrivCapAlias(val a: IOFile^):
  private type MyCap^ = CapSet^{a}
  private type Bounded^ <: CapSet^{a}
  val covAlias =
    val fn: () ->{MyCap} Int = ???
    fn
  val invAlias =
    val b: Inv[IOFile^{MyCap}] = ???
    b
  val covBounded =
    val fn: () ->{Bounded} Int = ???
    fn

class MutSetter(val a: Ref^) extends Mutable:
  var cur = a

// Non-capability TermRef prefix must not be widened to a pure object reference.
object PureObj:
  private type PrivIO^ <: CapSet^{caps.any.only[IO]}
  private val secret: IOFile^{PrivIO} = ???
class PureObj:
  def leakFn() =
    val s = PureObj.secret
    () => s.read()

// Class nested inside a local class in a non-inline method is still local.
object NestedLocal:
  def foo(): Unit =
    class LocalOuter:
      class NestedInner extends Mutable:
        val b = Box(Ref())
        val b2 = b
    ()

// `caps.any` alongside `caps.fresh.only[IO]` must preserve `caps.fresh.only[IO]`.
object AnyPlusFreshIO:
  def mk =
    val local = Uncl()
    (x: Int) =>
      val freshIO = IOFile()
      () =>
        local.use()
        freshIO.read()

// Private abstract capset bounded by empty `CapSet^{}` stays pure.
class EmptyCapHost:
  private type Empty^ <: CapSet^{}
  val emptyFn =
    val fn: () ->{Empty} Int = ???
    fn

// Local class with `self =>` inside `transparent inline def`.
trait Useable:
  def use(): Int

class InlineSelfHost(val f: IOFile^):
  private val priv: IOFile^{f} = f
  transparent inline def mkSelf() =
    final class Local extends Useable:
      self =>
      def use() = priv.read()
    new Local

  // Hits `!reified.exists` on `Local`'s `self =>` because `priv2` is private to
  // the local enclosing class `Outer` (outside `Local`'s access boundary), forcing
  // the `@caps.inferred` fallback on `impl.self.tpt`.
  transparent inline def mkSelfUnpicklable(g: IOFile^) =
    class Outer:
      private val priv2: IOFile^{g} = g
      final class Local extends Useable:
        self =>
        def use() = priv2.read()
      def mk() =
        val loc = new Local
        () => loc.use()
    new Outer().mk()

  transparent inline def mkSelfUnpicklableChained(g: IOFile^) =
    mkSelfUnpicklable(g)

  // Local class with `self =>` referencing `self` directly and hitting `!reified.exists`.
  transparent inline def mkSelfRef(g: IOFile^) =
    class Outer:
      private val priv2: IOFile^{g} = g
      final class Local extends Useable:
        self =>
        def use() = priv2.read()
        def getSelf(): Local^{self} = self
      def mk() =
        val loc = new Local
        () => loc.getSelf().use()
    new Outer().mk()

  // Forward reference to an `@caps.inferred` def returning an invariant `Inv`
  // inside `transparent inline def` (verifies `Setup.toTypeTree` restores inferred status).
  transparent inline def mkForwardInferred(g: IOFile^) =
    class Outer:
      private val priv2: IOFile^{g} = g
      private def expect(b: Inv[() ->{priv2} Int]): Int = b.x()
      def caller(): Int = expect(helper())
      def helper() = Inv(() => priv2.read())
      def mk() = () => caller()
    new Outer().mk()

// Top-level class with `self =>` AND `opaque type` across separate compilation.
final class SelfOpaque(val f: IOFile^) extends Useable:
  self =>
  opaque type Token = Int
  def makeToken(): Token = f.read()
  def readToken(t: Token): Int = t
  def use(): Int = readToken(makeToken())

// RefinedType edge cases:
// 1. Alias carrying `@retainsCap` with strict subtype `rawWiden <: mbrInfo`.
type FnAlias = () => Int
trait SubFn extends (() => Int)
class AliasHolder(val f: FnAlias)
object RefinedEdge:
  def mkAliasHolder(s: SubFn^) = AliasHolder(s)

  // 2. Unbounded generic `T` instantiated to singleton `f.type`, refined with local alias.
  class GenSingHolder[T](val x: T)
  def mkGenSingHolder(f: IOFile^) =
    val local: f.type = f
    GenSingHolder[f.type](local)

  // 3. Local subclass passed to capturing parameter must widen to `mbrInfo` without leaking local class.
  trait BaseCap:
    def read(): Int
  class SubHolder(val x: BaseCap^)
  def mkSubHolder(f: IOFile^) =
    class LocalSub extends BaseCap:
      def read() = f.read()
    val s = new LocalSub
    SubHolder(s)

// CleanupRetains through `@retainsCap` on inferred local function type.
object CleanupTest:
  def id[T](x: T): T = x
  def test() =
    val local = IOFile()
    val f = id((x: IOFile^{local}) => local.read())
    f

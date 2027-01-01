package q
import p.*

def test(f: File^, f2: File^): Unit =
  val ons = new OpaqueNamedSelf(f)
  val _: () ->{f} File^{f} = ons.g
  val _: () -> File = ons.g // error

  // Subclassing `OpaqueNamedSelf` across compilation units requires:
  // 1. its pickled self type to retain `any` (not pure) so `sub` can capture `f2`, and
  // 2. `SymUtils.declaredSelfTypeAsSeenFrom` to strip opaque refinements underneath
  //    `AnnotatedType` so the subclass does not inherit opaque-alias refinements.
  val sub = new OpaqueNamedSelf(f):
    def extra(): Int = f2.read()
  val _: OpaqueNamedSelf^{f, f2} = sub
  val _: OpaqueNamedSelf^{f} = sub // error

  val fons = new FinalOpaqueNamedSelf(f)
  val _: () ->{f} Int = () => fons.use()
  val _: () -> Int = () => fons.use() // error

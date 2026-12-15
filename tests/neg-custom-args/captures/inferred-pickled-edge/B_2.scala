package q
import p.*
import caps.*

def test(f: File^, g: File^, o: OuterPrivObj^, ra: Ref^, rb: Ref^) =
  val w: Inv[? <: Ref^] = O.okWild()
  val wBad: Inv[? <: Ref^{}] = O.okWild() // error

  val mk = O.mkInvFresh()
  val r1 = mk()
  val _: Ref^ = r1.x
  val rBad: Inv[Ref^{}] = mk() // error

  val mkF = O.mkFunFresh()
  val rf = mkF()
  val _: () => Int = rf.x
  val rfBad: () -> Int = rf.x // error

  val (dr, di) = O.mkDepFresh()(ra)
  val _: Ref^{ra} = dr
  val _: Ref^ = di.x
  val diBad: Inv[Ref^{}] = di // error

  val (pr2, pi2) = O.mkPolyFresh()(ra)
  val _: Ref^{ra} = pr2
  val _: Ref^ = pi2.x
  val pi2Bad: Inv[Ref^{}] = pi2 // error

  O.mkContraPoly()([C^] => (x: File^{C}) => ())

  val (oi, ofn) = O.mkOuterAndInnerFresh()()
  val _: Ref^ = oi.x
  val _: Ref^ = ofn()
  val _: Ref^{} = ofn() // error

  val pr = O.explicitAndCCRef(f, ???)
  val _: f.type = pr._1.a
  val _: File^ = pr._2.a
  val _: File^{f} = pr._2.b
  val prBad: File^{} = pr._2.a // error

  val ar = O.mkAliasRef(f)
  val _: f.type = ar.a

  val wd = O.explicitAndCCRefDistinct(f, g, ???)
  val _: f.type = wd._1.a
  val _: File^{g} = wd._2.a
  val wdBad: File^{} = wd._2.a // error

  val po: () ->{o} Unit = o.pubPrivObj
  val poBad: () -> Unit = o.pubPrivObj // error
  val pn: () ->{o} Unit = o.pubNested
  val pnBad: () -> Unit = o.pubNested // error

  val bni: ((=> Int) => Int) | Int = O.byNameOrInt(true, x => x)

  val xs: List[File^{f}] = O.mkList(f)
  val xsBad: List[File^{}] = O.mkList(f) // error

  val ons = new OpaqueNamedSelf(f)
  val _: () ->{f} File^{f} = ons.g
  val _: () -> File = ons.g // error

  val in = ProjTest.mkInner(ra)
  val _: Ref^{ra} = in.get
  in.set(rb) // error

  val da = new DefaultArgCap(f)
  val _: () ->{f} File^{f} = da.foo()
  val _: () -> File^{f} = da.foo() // error

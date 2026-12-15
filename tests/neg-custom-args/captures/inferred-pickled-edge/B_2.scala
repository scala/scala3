package q
import p.*
import caps.*

def test(f: File^, o: OuterPrivObj^, ra: Ref^, rb: Ref^) =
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

  val pr = O.explicitAndCCRef(f, ???)
  val _: f.type = pr._1.a
  val _: File^ = pr._2.a
  val _: File^{f} = pr._2.b
  val prBad: File^{} = pr._2.a // error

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

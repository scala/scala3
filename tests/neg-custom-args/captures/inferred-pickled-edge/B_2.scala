package q
import p.*
import caps.*

def test(f: File^, o: OuterPrivObj^) =
  val w: Inv[? <: Ref^] = O.okWild()
  val wBad: Inv[? <: Ref^{}] = O.okWild() // error

  val mk = O.mkInvFresh()
  val r1 = mk()
  val _: Ref^ = r1.x
  val rBad: Inv[Ref^{}] = mk() // error

  val po: () ->{o} Unit = o.pubPrivObj
  val poBad: () -> Unit = o.pubPrivObj // error

  val bni: ((=> Int) => Int) | Int = O.byNameOrInt(true, x => x)

  val xs: List[File^{f}] = O.mkList(f)
  val xsBad: List[File^{}] = O.mkList(f) // error

  val ons = new OpaqueNamedSelf(f)
  val _: () ->{f} File^{f} = ons.g
  val _: () -> File = ons.g // error

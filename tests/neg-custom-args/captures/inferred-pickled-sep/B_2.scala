package q
import p.*

def useBoth(a: Holder^, b: Ref^): Unit = ()

def testSep(h: Holder^) =
  val r1 = O.getFrom(h)
  useBoth(h, r1) // error

  val r2 = h.getOwn()
  useBoth(h, r2) // error

  val r3 = O.mkFresh()
  useBoth(h, r3) // ok

  val r4 = O.mkFreshFun()
  useBoth(h, r4) // ok

def testRO(h: Holder^) =
  val r: Ref^{h.rd} = h.getOwnRO()

package q
import p.*
import caps.*

def test(f: IOFile^, g: IOFile^, p: PrivCapAlias^, m: MutSetter^, r: Ref^): Unit =
  val cl: () ->{caps.any.only[IO]} Int = O.mkClassifiedLocal()
  val clBad: () -> Int = O.mkClassifiedLocal() // error

  val cp: () ->{caps.any.only[IO]} Int = O.mkClassifiedPriv()
  val cpBad: () -> Int = O.mkClassifiedPriv() // error

  val ro: () ->{caps.any.rd} Int = O.mkLocalRO()
  val roBad: () -> Int = O.mkLocalRO() // error

  val lac: () ->{f} Int = O.mkLocalAliasCov(f)
  val lacBad: () -> Int = O.mkLocalAliasCov(f) // error

  val lai = O.mkLocalAliasInv(f)
  val _: IOFile^{f} = lai.x
  lai.set(g) // error

  val aws: () => Int = O.mkAnyWithSibling(f)
  val awsBad: () -> Int = O.mkAnyWithSibling(f) // error

  val sb = O.mkSingBox(f)
  val _: IOFile^{f} = sb.x
  val sbBad: IOFile^{} = sb.x // error

  val ca: () ->{p.a} Int = p.covAlias
  val caBad: () -> Int = p.covAlias // error

  val _: IOFile^{p.a} = p.invAlias.x
  p.invAlias.set(g) // error

  val cb: () ->{p.a} Int = p.covBounded
  val cbBad: () -> Int = p.covBounded // error

  m.cur = m.a
  m.cur = r // error

def testMore(o: PureObj, eh: EmptyCapHost, ish: InlineSelfHost^): Unit =
  val ioFn: () ->{caps.any.only[IO]} Int = o.leakFn()
  val pureFn: () -> Int = o.leakFn() // error

  val afFn = AnyPlusFreshIO.mk
  val afG = afFn(1)
  val afPure: () -> Int = afG // error

  val emptyRes: () -> Int = eh.emptyFn

  val loc = ish.mkSelf()
  val locFn = () => loc.use()
  val locOk: () ->{ish} Int = locFn
  val locBad: () -> Int = locFn // error

  val cf = CleanupTest.test()
  val cfBad: IOFile -> Int = cf // error

def testInline(f: IOFile^): Unit =
  O.okInline()
  val tf: IOFile^{f} = O.okTransInline(f)
  val tfBad: IOFile^{} = O.okTransInline(f) // error // error

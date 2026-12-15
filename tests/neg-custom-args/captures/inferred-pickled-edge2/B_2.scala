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

def testInline(f: IOFile^, ish: InlineSelfHost^, s: SubFn^): Unit =
  O.okInline()
  val tf: IOFile^{f} = O.okTransInline(f)
  val tfBad: IOFile^{} = O.okTransInline(f) // error // error

  val u1Fn = ish.mkSelfUnpicklable(f)
  val u1Ok: () ->{f} Int = u1Fn
  val u1Bad: () -> Int = u1Fn // error

  val u2Fn = ish.mkSelfUnpicklableChained(f)
  val u2Ok: () ->{f} Int = u2Fn
  val u2Bad: () -> Int = u2Fn // error

  val u3Fn = ish.mkSelfRef(f)
  val u3Ok: () ->{f} Int = u3Fn
  val u3Bad: () -> Int = u3Fn // error

  val u4Fn = ish.mkForwardInferred(f)
  val u4Ok: () ->{f} Int = u4Fn
  val u4Bad: () -> Int = u4Fn // error

  val so = new SelfOpaque(f)
  val soOk: () ->{f} Int = () => so.use()
  val soBad: () -> Int = () => so.use() // error

  val ah = RefinedEdge.mkAliasHolder(s)
  val ahOk: () ->{s} Int = ah.f
  val ahBad: () -> Int = ah.f // error

  val gsh = RefinedEdge.mkGenSingHolder(f)
  val gshExact: RefinedEdge.GenSingHolder[f.type] = gsh
  val gshOk: IOFile^{f} = gsh.x
  val gshBad: IOFile^{} = gsh.x // error

  val sh = RefinedEdge.mkSubHolder(f)
  val shOk: RefinedEdge.BaseCap^{f} = sh.x
  val shBad: RefinedEdge.BaseCap^{} = sh.x // error

package q
import p.*
import caps.*

def test(f: IOFile^, g: IOFile^, p: PrivCapAlias^, m: MutSetter^, r: Ref^): Unit =
  val cl: () ->{caps.any.only[IO]} Int = O.mkClassifiedLocal()
  val clBad: () -> Int = O.mkClassifiedLocal() // error

  val cp: () => Int = O.mkClassifiedPriv()
  val cpBad: () -> Int = O.mkClassifiedPriv() // error

  val ro: () ->{caps.any.rd} Int = O.mkLocalRO()
  val roBad: () -> Int = O.mkLocalRO() // error

  val lac: () => Int = O.mkLocalAliasCov(f)
  val lacBad: () -> Int = O.mkLocalAliasCov(f) // error

  val aws: () => Int = O.mkAnyWithSibling(f)
  val awsBad: () -> Int = O.mkAnyWithSibling(f) // error

  val sb = O.mkSingBox(f)
  val _: IOFile^{f} = sb.x
  val sbBad: IOFile^{} = sb.x // error

  val ca: () => Int = p.covAlias
  val caBad: () -> Int = p.covAlias // error

  val cb: () => Int = p.covBounded
  val cbBad: () -> Int = p.covBounded // error

  m.cur = m.a
  m.cur = r // error

def testMore(o: PureObj, eh: EmptyCapHost): Unit =
  val ioFn: () => Int = o.leakFn()
  val pureFn: () -> Int = o.leakFn() // error

  val emptyRes: () -> Int = eh.emptyFn

  val cf = CleanupTest.test()
  val cfBad: IOFile -> Int = cf // error

def testRefined(f: IOFile^, s: SubFn^): Unit =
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

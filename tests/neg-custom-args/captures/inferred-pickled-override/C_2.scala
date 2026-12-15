package q
import p.*
import caps.*

class SubSep(a0: IOFile^) extends Base(a0):
  override def fn() = () => a.read()
  override val v = () => a.read()
  override def inv() = ???

class SubSepPureRhs(a0: IOFile^) extends Base(a0):
  override def fn() = () => 1

class BadSubSep(a0: IOFile^, b: IOFile^) extends Base(a0):
  override def fn() = () => b.read() // error

def test(
  sb: SubBeforeBase^,
  s1: SubSame^,
  s2: SubAfterExpl^,
  s3: SubChain2^,
  s4: SubJoint^,
  s5: SubSep^,
  sm: SubMixin^,
  sp: SubPureRhs^,
  ssp: SubSepPureRhs^,
  sap: SubAfterPure^,
  ec: SubAfterExplCap2^,
  g: IOFile^
): Unit =
  val okSbInv: Box[() ->{sb.a} Int] = sb.inv()
  val badSbInv: Box[() -> Int] = sb.inv() // error
  val okSbMk: IOFile^ = sb.mk()
  val okSbParam: () ->{g} Int = sb.withParam(g)
  val badSbParam: () -> Int = sb.withParam(g) // error
  val okSbPoly: () -> Int = sb.poly(42)
  val okSbBn: () ->{g} Int = sb.byName(g.read())

  val ok1: () ->{s1.a} Int = s1.fn()
  val bad1: () -> Int = s1.fn() // error
  val ok1v: () ->{s1.a} Int = s1.v
  val bad1v: () -> Int = s1.v // error
  val ok1f: IOFile^ = s1.freshVal

  val ok2: () ->{s2.a} Int = s2.fn()
  val bad2: () -> Int = s2.fn() // error
  val ok2Inv: Box[() ->{s2.a} Int] = s2.inv()
  val bad2Inv: Box[() -> Int] = s2.inv() // error

  val ok3: () ->{s3.a} Int = s3.fn()
  val bad3: () -> Int = s3.fn() // error

  val ok4: () ->{s4.a} Int = s4.fn()
  val bad4: () -> Int = s4.fn() // error
  val ok4v: () ->{s4.a} Int = s4.v
  val bad4v: () -> Int = s4.v // error
  val ok4Inv: Box[() ->{s4.a} Int] = s4.inv()

  val ok5: () ->{s5.a} Int = s5.fn()
  val bad5: () -> Int = s5.fn() // error
  val ok5Inv: Box[() ->{s5.a} Int] = s5.inv()

  val okSm: Box[() ->{sm.a} Int] = sm.inv()
  val badSm: Box[() -> Int] = sm.inv() // error

  // Joint and separate pure-RHS overrides of capturing Base.fn both inherit `() ->{a} Int`:
  val okSp: () ->{sp.a} Int = sp.fn()
  val badSp: () -> Int = sp.fn() // error
  val okSsp: () ->{ssp.a} Int = ssp.fn()
  val badSsp: () -> Int = ssp.fn() // error

  // Explicit narrowing in MidPure is preserved in SubAfterPure:
  val okSap: () -> Int = sap.fn()

  val okEc: Box[() ->{ec.a} Int] = ec.explCap()
  val badEc: Box[() -> Int] = ec.explCap() // error

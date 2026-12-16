package q
import p.*
import caps.*

class SubSep(a0: IOFile^) extends Base(a0):
  override def fn() = () => a.read()
  override val v = () => a.read()
  override def inv() = ???
  override def mk() = IOFile()
  override def withParam(y: IOFile^) = () => y.read()
  override def poly[U](y: U) = () => y
  override def byName(y: => Int) = () => y

class SubSepPureRhs(a0: IOFile^) extends Base(a0):
  override def fn() = () => 1

class BadSubSep(a0: IOFile^, b: IOFile^) extends Base(a0):
  override def fn() = () => b.read() // error

def test(
  s5: SubSep^,
  ssp: SubSepPureRhs^,
  sap: SubAfterPure^,
  ec: SubAfterExplCap2^,
  g: IOFile^
): Unit =
  val ok5: () ->{s5.a} Int = s5.fn()
  val bad5: () -> Int = s5.fn() // error
  val ok5v: () ->{s5.a} Int = s5.v
  val bad5v: () -> Int = s5.v // error
  val ok5Inv: Box[() ->{s5.a} Int] = s5.inv()
  val bad5Inv: Box[() -> Int] = s5.inv() // error
  val ok5Mk: IOFile^ = s5.mk()
  val ok5Param: () ->{g} Int = s5.withParam(g)
  val bad5Param: () -> Int = s5.withParam(g) // error
  val ok5Poly: () -> Int = s5.poly(42)
  val ok5Bn: () ->{g} Int = s5.byName(g.read())

  val okSsp: () ->{ssp.a} Int = ssp.fn()
  val badSsp: () -> Int = ssp.fn() // error

  val okSap: () -> Int = sap.fn()

  val okEc: Box[() ->{ec.a} Int] = ec.explCap()
  val badEc: Box[() -> Int] = ec.explCap() // error

package q
import p.*
import caps.*

class SubSep(a0: IOFile^) extends Base(a0):
  override def fn() = () => a.read()
  override val v = () => a.read()

class BadSubSep(a0: IOFile^, b: IOFile^) extends Base(a0):
  override def fn() = () => b.read() // error

def test(
  s1: SubSame^,
  s2: SubAfterExpl^,
  s3: SubChain2^,
  s4: SubJoint^,
  s5: SubSep^,
  ec: SubAfterExplCap2^
): Unit =
  val ok1: () ->{s1.a} Int = s1.fn()
  val bad1: () -> Int = s1.fn() // error
  val ok1v: () ->{s1.a} Int = s1.v
  val bad1v: () -> Int = s1.v // error

  val ok2: () ->{s2.a} Int = s2.fn()
  val bad2: () -> Int = s2.fn() // error

  val ok3: () ->{s3.a} Int = s3.fn()
  val bad3: () -> Int = s3.fn() // error

  val ok4: () ->{s4.a} Int = s4.fn()
  val bad4: () -> Int = s4.fn() // error
  val ok4v: () ->{s4.a} Int = s4.v
  val bad4v: () -> Int = s4.v // error

  val ok5: () ->{s5.a} Int = s5.fn()
  val bad5: () -> Int = s5.fn() // error

  val okEc: Box[() ->{ec.a} Int] = ec.explCap()
  val badEc: Box[() -> Int] = ec.explCap() // error

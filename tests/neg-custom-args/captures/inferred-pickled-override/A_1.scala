package p
import caps.*

class IOFile extends SharedCapability:
  def read(): Int = 42

class Box[T](val v: T)

class Base(val a: IOFile^):
  def fn() = () => a.read()
  val v = () => a.read()
  def pureFn() = () => 1
  def explPure(): () -> Int = () => 1
  def explCap(): Box[() ->{a} Int] = Box(() => a.read())

class SubSame(a0: IOFile^) extends Base(a0):
  override def fn() = () => a.read()
  override val v = () => a.read()

class MidExpl(a0: IOFile^) extends Base(a0):
  override def fn(): () ->{a} Int = () => a.read()

class SubAfterExpl(a0: IOFile^) extends MidExpl(a0):
  override def fn() = () => a.read()

class SubChain1(a0: IOFile^) extends Base(a0):
  override def fn() = super.fn()

class SubChain2(a0: IOFile^) extends SubChain1(a0):
  override def fn() = () => a.read()

class SubAfterExplCap(a0: IOFile^) extends Base(a0):
  override def explCap() = ???

class SubAfterExplCap2(a0: IOFile^) extends SubAfterExplCap(a0):
  override def explCap() = ???

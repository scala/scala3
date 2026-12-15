package p
import caps.*

class IOFile extends SharedCapability:
  def read(): Int = 42

class Box[T](val v: T)

class SubBeforeBase(a0: IOFile^) extends Base(a0):
  override def inv() = ???
  override def mk() = IOFile()
  override def withParam(y: IOFile^) = () => y.read()
  override def poly[U](y: U) = () => y
  override def byName(y: => Int) = () => y

class Base(val a: IOFile^) extends SharedCapability:
  def fn() = () => a.read()
  val v = () => a.read()
  def pureFn() = () => 1
  def explPure(): () -> Int = () => 1
  def explCap(): Box[() ->{a} Int] = Box(() => a.read())
  def inv() = Box(() => a.read())
  def mk() = IOFile()
  val freshVal = IOFile()
  def withParam(x: IOFile^) = () => x.read()
  def poly[T](x: T) = () => x
  def byName(x: => Int) = () => x

class SubSame(a0: IOFile^) extends Base(a0):
  override def fn() = () => a.read()
  override val v = () => a.read()
  override val freshVal = IOFile()

class MidExpl(a0: IOFile^) extends Base(a0):
  override def fn(): () ->{a} Int = () => a.read()
  override def inv(): Box[() ->{a} Int] = Box(() => a.read())

class SubAfterExpl(a0: IOFile^) extends MidExpl(a0):
  override def fn() = () => a.read()
  override def inv() = ???

trait InvTrait:
  self: Base^ =>
  def inv(): Box[() ->{a} Int]

class SubMixin(a0: IOFile^) extends Base(a0), InvTrait:
  override def inv() = ???

class SubPureRhs(a0: IOFile^) extends Base(a0):
  override def fn() = () => 1

class MidPure(a0: IOFile^) extends Base(a0):
  override def fn(): () -> Int = () => 1

class SubAfterPure(a0: IOFile^) extends MidPure(a0):
  override def fn() = () => 1

class SubChain1(a0: IOFile^) extends Base(a0):
  override def fn() = super.fn()

class SubChain2(a0: IOFile^) extends SubChain1(a0):
  override def fn() = () => a.read()

class SubAfterExplCap(a0: IOFile^) extends Base(a0):
  override def explCap() = ???

class SubAfterExplCap2(a0: IOFile^) extends SubAfterExplCap(a0):
  override def explCap() = ???

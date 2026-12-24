package p
import caps.*

class IOFile extends SharedCapability:
  def read(): Int = 42

class Box[T](val v: T)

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

class MidPure(a0: IOFile^) extends Base(a0):
  override def fn(): () -> Int = () => 1

class SubAfterPure(a0: IOFile^) extends MidPure(a0):
  override def fn() = () => 1

class SubAfterExplCap(a0: IOFile^) extends Base(a0):
  override def explCap() = ???

class SubAfterExplCap2(a0: IOFile^) extends SubAfterExplCap(a0):
  override def explCap() = ???

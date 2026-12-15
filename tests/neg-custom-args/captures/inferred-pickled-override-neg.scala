import caps.*

class IOFile extends SharedCapability:
  def read(): Int = 42

class Base(val a: IOFile^):
  def fn() = () => a.read()
  val v = () => a.read()
  def pureFn() = () => 1
  def explPure(): () -> Int = () => 1

class BadSub(a0: IOFile^, val b: IOFile^) extends Base(a0):
  override def fn() = () => b.read() // error
  override val v = () => b.read() // error
  override def pureFn() = () => a.read() // error
  override def explPure() = () => a.read() // error

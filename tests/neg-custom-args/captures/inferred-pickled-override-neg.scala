import caps.*

class IOFile extends SharedCapability:
  def read(): Int = 42

class Base(val a: IOFile^):
  def fn() = () => a.read()
  val v = () => a.read()
  def pureFn() = () => 1
  def explPure(): () -> Int = () => 1
  def withParam(x: IOFile^) = () => x.read()
  def byName(x: => Int) = () => x

class SubBn(a0: IOFile^) extends Base(a0):
  override def byName(y: => Int) = () => y

def testByNameJoint(s: SubBn^, g: IOFile^): Unit =
  val ok: () ->{g} Int = s.byName(g.read())
  val bad: () -> Int = s.byName(g.read()) // error

class MidPure(a0: IOFile^) extends Base(a0):
  override def fn(): () -> Int = () => 1

class BadSub(a0: IOFile^, val b: IOFile^) extends Base(a0):
  override def fn() = () => b.read() // error
  override val v = () => b.read() // error
  override def pureFn() = () => a.read() // error
  override def explPure() = () => a.read() // error
  override def withParam(y: IOFile^) = () => b.read() // error

class BadAfterPure(a0: IOFile^) extends MidPure(a0):
  override def fn() = () => a.read() // error

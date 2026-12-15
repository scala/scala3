package p
import language.experimental.modularity
import caps.*

class File:
  def read(): Int = 42
class IOFile extends SharedCapability:
  def read(): Int = 42

trait Gen[T]:
  def f: T

class SubGen(val a: IOFile^) extends Gen[IOFile^{a}]:
  def f = a

class SubGenFn(val a: IOFile^) extends Gen[() ->{a} IOFile^{a}]:
  def f = () => a

class SubGenId(val a: IOFile^) extends Gen[(x: IOFile^{a}) -> IOFile^{a}]:
  def f = x => x

trait GenOr[T]:
  def f: T | Int

class SubGenOr(val a: IOFile^, val b: Boolean) extends GenOr[IOFile^{a}]:
  def f = if b then a else 42

trait GenRefined[T <: File^]:
  def f: T { def read(): Int }

class SubGenRefined(val a: File^) extends GenRefined[File^{a}]:
  def f = a

trait HasG:
  def g: IOFile^

trait ParentRefinedDef:
  def h: HasG { def g: IOFile^ }

class SubRefinedDef extends ParentRefinedDef:
  def h = new HasG { def g: IOFile^ = IOFile() }

class CycParent1(val a: IOFile^):
  val x = { val c = new CycChild1(a); a }

class CycChild1(a: IOFile^) extends CycParent1(a):
  override val x = a

class CycChild2(a: IOFile^) extends CycParent2(a):
  override val x = a

class CycParent2(val a: IOFile^):
  val x = { val c = new CycChild2(a); a }

trait Rec:
  def f(n: Int): IOFile^

class SubRec extends Rec:
  def f(n: Int) = if n == 0 then IOFile() else f(n - 1)

trait ValParent:
  val f: IOFile^

class ValSub extends ValParent, SharedCapability:
  val f = IOFile()

trait TrackedParent:
  tracked val x: IOFile^

class TrackedSub(val a: IOFile^) extends TrackedParent:
  val x = a

// Check same-unit usage of unboxed generic parent overrides and tracked/recursive overrides:
def testSameUnit(
  sg: SubGen^,
  sgf: SubGenFn^,
  sgi: SubGenId^,
  sgo: SubGenOr^,
  sgr: SubGenRefined^,
  srd: SubRefinedDef,
  p1: CycParent1^,
  c1: CycChild1^,
  p2: CycParent2^,
  c2: CycChild2^,
  sr: SubRec,
  vs: ValSub^,
  ts: TrackedSub^
): Unit =
  val okPure: () ->{sg} IOFile^{sg.a} = () => sg.f
  val okFn: () ->{sgf.a} IOFile^{sgf.a} = sgf.f
  val okId: (x: IOFile^{sgi.a}) -> IOFile^{sgi.a} = sgi.f
  val okOr: () ->{sgo} (IOFile^{sgo.a} | Int) = () => sgo.f
  val okRef: () ->{sgr} (File { def read(): Int })^{sgr.a} = () => sgr.f
  val okRefinedDef: HasG { def g: IOFile^ } = srd.h
  val okRefinedCall: IOFile^ = srd.h.g
  val okCyc1p: IOFile^{p1.a} = p1.x
  val okCyc1c: IOFile^{c1.a} = c1.x
  val okCyc2p: IOFile^{p2.a} = p2.x
  val okCyc2c: IOFile^{c2.a} = c2.x
  val okRec: IOFile^ = sr.f(3)
  val okVal: IOFile^ = vs.f
  val okTracked: IOFile^{ts.a} = ts.x

class Box[A](val value: A)
def id[A](x: A): A = x

inline def inlinePoly(x: File^): File^{x} =
  val f = Box([C^] => (f: File^{C}) => f)
  f.value[{x}](x)

inline def inlineId(f: IOFile^): () ->{f} IOFile^{f} =
  val g: () ->{f} IOFile^{f} = () => f
  id(g)

def testBoxLubOk(
  c: Boolean,
  a: File^,
  b: File^,
  io: IOFile^,
  g1: [D^ <: {a}] -> (x: File^{D}) -> Unit,
  g2: [D^ <: {b}] -> (x: File^{D}) -> Unit
): Unit =
  val box1 = Box([C^] => (f: File^{C}) => if c then g1 else g2)
  val box2 = Box([C^] => (f: File^{C}) => if c then g2 else g1)
  box1.value[{a}](a)[{}](File())
  box2.value[{a}](a)[{}](File())
  val r1: File^{a} = inlinePoly(a)
  val r2: () ->{io} IOFile^{io} = inlineId(io)

package q
import p.*
import caps.*

def testSepUnit(
  sg: SubGen^,
  sgf: SubGenFn^,
  sgi: SubGenId^,
  sgo: SubGenOr^,
  sgr: SubGenRefined^,
  srd: SubRefinedDef,
  c1: CycChild1^,
  c2: CycChild2^,
  sr: SubRec,
  vs: ValSub^,
  ts: TrackedSub^,
  c: Boolean,
  a: File^,
  b: File^,
  io: IOFile^,
  g1: [D^ <: {a}] -> (x: File^{D}) -> Unit,
  g2: [D^ <: {b}] -> (x: File^{D}) -> Unit
): Unit =
  val okPure: () ->{sg} IOFile^{sg.a} = () => sg.f
  val okFn: () ->{sgf.a} IOFile^{sgf.a} = sgf.f
  val okId: (x: IOFile^{sgi.a}) -> IOFile^{sgi.a} = sgi.f
  val okOr: () ->{sgo} (IOFile^{sgo.a} | Int) = () => sgo.f
  val okRef: () ->{sgr} (File { def read(): Int })^{sgr.a} = () => sgr.f
  val okRefinedDef: HasG { def g: IOFile^ } = srd.h
  val okRefinedCall: IOFile^ = srd.h.g
  val okCyc1: IOFile^{c1.a} = c1.x
  val okCyc2: IOFile^{c2.a} = c2.x
  val okRec: IOFile^ = sr.f(3)
  val okVal: IOFile^ = vs.f
  val okTracked: IOFile^{ts.a} = ts.x
  val okInlinePoly: File^{a} = inlinePoly(a)
  val okInlineId: () ->{io} IOFile^{io} = inlineId(io)
  val badTracked: IOFile^{} = ts.x // error
  val badGen: IOFile^{} = sg.f // error
  val badGenFn: () -> IOFile^{sgf.a} = sgf.f // error
  val badGenOr: IOFile^{} | Int = sgo.f // error
  val badGenRef: File { def read(): Int } = sgr.f // error
  val badInlineId: () -> IOFile^{io} = inlineId(io) // error
  val badCyc1: IOFile^{} = c1.x // error
  val badCyc2: IOFile^{} = c2.x // error
  val badRec: IOFile^{} = sr.f(3) // error
  val badVal: IOFile^{} = vs.f // error
  val badInlinePoly: File = inlinePoly(a) // error

  val box1 = Box([C^] => (f: File^{C}) => if c then g1 else g2)
  val box2 = Box([C^] => (f: File^{C}) => if c then g2 else g1)
  box1.value[{a}](a)[{a}](a) // error // error
  box2.value[{a}](a)[{b}](b) // error // error

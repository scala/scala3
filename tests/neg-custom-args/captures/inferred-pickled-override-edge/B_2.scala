package q
import p.*
import caps.*

def testSepUnit(
  sg: SubGen^,
  sgf: SubGenFn^,
  sgi: SubGenId^,
  sgo: SubGenOr^,
  sgr: SubGenRefined^,
  sr: SubRec,
  vs: ValSub^,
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
  val okRec: IOFile^ = sr.f(3)
  val okVal: IOFile^ = vs.f
  val okInlineId: () ->{io} IOFile^{io} = inlineId(io)
  val badGen: IOFile^{} = sg.f // error
  val badGenFn: () -> IOFile^{sgf.a} = sgf.f // error
  val badGenOr: IOFile^{} | Int = sgo.f // error
  val badGenRef: File { def read(): Int } = sgr.f // error
  val badInlineId: () -> IOFile^{io} = inlineId(io) // error
  val badRec: IOFile^{} = sr.f(3) // error
  val badVal: IOFile^{} = vs.f // error

  val box1 = Box([C^] => (f: File^{C}) => if c then g1 else g2)
  val box2 = Box([C^] => (f: File^{C}) => if c then g2 else g1)
  box1.value[{a}](a)[{a}](a) // error // error
  box2.value[{a}](a)[{b}](b) // error // error

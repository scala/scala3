package q
import caps.*
import p.*

def test(c: Ctrl, f: File^{any.except[Control]}, fAny: File^, r: Ref^) =
  val _: () ->{c} Ctrl = O.mkCtrl(c)
  val _: () ->{any.only[Control]} Ctrl = O.mkCtrl(c)
  val _: () -> Ctrl = O.mkCtrl(c) // error

  val _: () ->{f} File^{f} = O.mkExcept(f)
  val _: () ->{any.except[Control]} File^{any.except[Control]} = O.mkExcept(f)
  val _: () -> File^{f} = O.mkExcept(f) // error

  val _: () ->{r.rd} Int = O.mkRO(r)
  val _: () -> Int = O.mkRO(r) // error

  val _: Object^{any.only[Control]} = O.mkClassifiedAny()
  val _: Object = O.mkClassifiedAny() // error

  val _: Int = O.takeByName(x => x + 1)(41)
  val _: Int = O.byNameCapture(fAny)(x => x)
  val bad: (->{fAny} Int) -> Int = x => x
  val _: Int = O.byNameCapture(f)(bad) // error

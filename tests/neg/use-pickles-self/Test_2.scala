package test
import language.experimental.captureChecking

// The inferred use set of `Inner` is read from TASTy. It contains `Cap`
// but not `Inner` itself.
class Test:
  def f(o: Outer): Object = o.Inner               // error
  def g(o: Outer): Object^{Cap} = o.Inner
  def h(o: Outer): Object^{Cap} = o.Inner.self

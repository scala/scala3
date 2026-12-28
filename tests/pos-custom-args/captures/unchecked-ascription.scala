import language.experimental.captureChecking

// The type of `e` in an ascription `e: @unchecked` is inferred, so it is not
// checked for well-formedness. Here it contains a skolem for the closure
// argument of `map`.
def f(xs: Seq[AnyRef]) =
  val Seq(sam: String) = xs.map(x => x): @unchecked
  sam

def g(xs: Seq[AnyRef]) =
  xs.map(x => x): @unchecked

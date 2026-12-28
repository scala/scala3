import language.experimental.captureChecking
import scala.compiletime.summonInline

trait C

// Like ambiguous-given-capture-set.scala, for givens summoned during inlining

inline def inlined(a: C^): Unit =
  summonInline[C^{a}]

def test(using x: C^, y: C^): Unit =
  inlined(x)  // error

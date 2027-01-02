package p
import caps.*

class Console extends ExclusiveCapability:
  def log(s: String): Unit = ()

val console: Console = Console()

// Pure mutual cycle of explicit `uses` clauses (unpickled as `Const` capture sets in B_2.scala).
object A uses B:
  def f(): Int = B.g()
object B uses A:
  def g(): Int = A.f()

// Impure mutual cycle (also uses `console`).
object C uses D, console:
  def f(): Int = { console.log("c"); D.g() }
object D uses C, console:
  def g(): Int = C.f()

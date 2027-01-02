package p
import caps.*

def crashIfAliased(a: File^, b: File^): Unit =
  a.closed = true
  b.read()

// Separate-compilation soundness exploit: without rejecting `box2` in A_1.scala,
// all three files compile cleanly under separation checking and running `p.Test`
// throws `RuntimeException: USE AFTER CLOSE` because `o.box` and `o.box2` unpickle
// with independent LocalCaps.
@main def Test(): Unit =
  val o = new Outer // error: A_1.scala did not compile
  val x1 = o.box.x
  val x2 = o.box2.x
  crashIfAliased(x1, x2)

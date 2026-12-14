package q
import p.*

def testOk(f: () -> Int) =
  val g1: Ref^{} -> Int = A.mkContravariant()
  val g2: (() -> Int) -> Int = A.mkContravariantFun()
  g2(f)

def testErr(r: Ref^, f: () => Int) =
  A.mkContravariant()(r)     // error
  A.mkContravariantFun()(f)  // error

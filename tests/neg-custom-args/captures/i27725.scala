import language.experimental.captureChecking

opaque type NonEmptyHandler[A] = A => Any
opaque type ~!>[A, B] = A -> Option[B]
type ~|>[A, B] = A -> Option[B]

def testRefinedOpaque(h: NonEmptyHandler[Int] { def apply(x: Int): Int }): Nothing = h // error
def testImpureCapturing(a: AnyRef^)(x: (Int => Unit)^{a}): Nothing = x // error
def testPolyCapturing(a: AnyRef^)(x: ([A] -> A -> Int)^{a}): Nothing = x // error
def testInfixCapturing(a: AnyRef^)(x: (Int ~|> String)^{a}): Nothing = x // error
def testOpaqueInfixCapturing(a: AnyRef^)(x: (Int ~!> String)^{a}): Nothing = x // error

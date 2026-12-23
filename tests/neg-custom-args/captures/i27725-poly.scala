import language.experimental.captureChecking

def testPolyCC(a: AnyRef^)(x: ([A] -> A -> Int)^{a}): [A] -> A -> Int = x // error
def testPolyCap(x: ([A] -> A -> Int)^): [A] -> A -> Int = x // error

import language.experimental.captureChecking

class C
class D

def test1(a: C^, b: C^): Unit =
  given g: C^{a} = b  // error

def test2(a: D^, b: D^): Unit =
  given D^{b} = a  // error

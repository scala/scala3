import language.experimental.captureChecking

// The call site is checked before the definition in B.scala is set up.
class C(f: () => Int):
  def a = pureInlineByName(f())  // error

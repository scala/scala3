import language.experimental.captureChecking

// The call sites are checked before the definitions in B.scala are set up.
// The by-name parameter of the inline method must still be impure.
class C(f: () => Int):
  def a = byName(f())
  def b = inlineByName(f())

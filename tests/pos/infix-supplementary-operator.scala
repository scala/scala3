//> using options -Werror

// Symbolic operators outside the Basic Multilingual Plane can be used infix without `infix`.
case class C(n: Int):
  def 🌀(c: C): C = C(n * c.n)
  def 🌀=(c: C): C = C(n * c.n)
  def a_🌀(c: C): C = C(n * c.n)

def test(c: C, d: C): List[C] =
  List(c 🌀 d, c 🌀= d, c a_🌀 d)

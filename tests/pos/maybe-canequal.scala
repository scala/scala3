//> using options -Yexplicit-nulls
import language.experimental.errorHandling

class A
class B

object Universal:
  def test(s: String?, t: String, i: Int ? String, a: A?, b: B) =
    s == t
    t == s
    s != "x"
    i == 1
    1 == i
    s == s
    a == b   // as for A == B: universal equality for classes without CanEqual

object Strict:
  import language.strictEquality
  class C derives CanEqual
  def test(s: String?, s2: String?, t: String, c: C?, c1: C) =
    s == t
    t == s
    s == s2
    c == c1
    c1 == c

//> using options -Yexplicit-nulls
import language.experimental.errorHandling

class A
class B

object Universal:
  def test(s: String?, t: String, a: A?, b: B) =
    s == t
    t == s
    s != "x"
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

  // Two maybe types are comparable if both their payload types and their error types are
  class E derives CanEqual
  def maybes(i: Int ? E, j: Int ? E, c: C ? E, c2: C?, s: String?) =
    i == j
    c == c
    c2 == c2
    s == s
    i != j

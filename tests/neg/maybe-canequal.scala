//> using options -Yexplicit-nulls
import language.experimental.errorHandling

object Universal:
  def test(s: String?, n: Int?) =
    s == 1   // error
    1 == s   // error
    n == "a" // error

object Strict:
  import language.strictEquality
  class B
  class C derives CanEqual
  def test(s: String?, b: B?, b1: B, c: C?) =
    b == b1  // error: B has no CanEqual instance
    c == b1  // error
    s == 1   // error

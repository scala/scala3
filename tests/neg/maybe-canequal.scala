//> using options -Yexplicit-nulls
import language.experimental.errorHandling

object Universal:
  def test(s: String?, n: Int?) =
    s == 1   // error
    1 == s   // error
    n == "a" // error

  // A value is comparable with a maybe type only if the error type is `Null`
  def withErr(i: Int ? String) =
    i == 1   // error
    1 == i   // error

object Strict:
  import language.strictEquality
  class B
  class C derives CanEqual
  def test(s: String?, b: B?, b1: B, c: C?) =
    b == b1  // error: B has no CanEqual instance
    c == b1  // error
    s == 1   // error

  // Two maybe types are comparable only if both their payload types and
  // their error types are
  class ErrA
  class ErrB
  class E derives CanEqual
  def maybes(x: Int ? ErrA, y: Int ? ErrB, z: Int ? ErrA, c: C ? E, b2: B ? E) =
    x == y   // error: ErrA and ErrB cannot be compared
    x == z   // error: ErrA has no CanEqual instance
    c == b2  // error: C and B cannot be compared

  // A value is comparable with a maybe type only if the error type is `Null`
  def withErr(i: Int ? String, j: Int?) =
    i == 1   // error
    1 == i   // error
    j == 1
    1 == j

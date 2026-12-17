//> using options -experimental

// The erasure of maybe types must not depend on whether the code using them is
// compiled with `-Yexplicit-nulls`.
import scala.compiletime.Maybe

class Impl extends Lib.T:
  def m(x: Maybe[String, Null]): Maybe[String, Null] = x

@main def Test =
  assert(Lib.f(Lib.g: Maybe[String, Null]) == (Lib.g: Maybe[String, Null]))
  val t: Lib.T = Impl()
  assert(t.m(Lib.g) == (Lib.g: Maybe[String, Null]))

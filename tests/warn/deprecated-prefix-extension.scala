//> using options -deprecation

class Vec(val x: Int)

extension (v: Vec)
  @deprecated("no", "1.0") def unary_- : Vec = v

object Op:
  opaque type T = Int
  object T:
    def apply(i: Int): T = i
    extension (t: T) @deprecated("no", "1.0") def unary_- : T = t

object Use:
  import Op.T
  def lexical(vec: Vec) =
    -vec // warn
    vec
  def implicitScope(t: T) =
    -t // warn
    t

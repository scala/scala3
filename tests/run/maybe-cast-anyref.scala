//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// The runtime representation of a maybe value (`Fail` / `Valid`) can be seen
// as `AnyRef` without casts. `AnyRef` must therefore not be treated as
// "neither null nor maybe": `Ok(x)` must wrap such a value instead of
// reinterpreting it. (Implicit widening of `AnyRef` to `AnyRef ? E` is
// rejected, see tests/neg/maybe-adapt.scala.)

def generic[A](x: A): A ? Int = Ok(x)
def specialized(x: AnyRef): AnyRef ? Int = Ok(x)

def show[A](m: A ? Int): String = m match
  case Ok(x) => s"Ok($x)"
  case Err(n) => s"Err($n)"

@main def Test() =
  (Err("inner"): Any) match
    case r: AnyRef =>
      println(show(generic(r)))
      println(show(specialized(r)))
    case _ => ()
  (Ok(null): (String | Null)?) match
    case r: AnyRef =>
      println(show(generic(r)))
      println(show(specialized(r)))
    case _ => ()

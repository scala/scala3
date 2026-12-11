import scala.Conversion.into

class S
object S:
  given Conversion[Int, S] = _ => S()

def f(x: into[S]): String = ""
def withOpt[U](op: Option[U] ?=> String): String = op(using None)
def res[T](using o: Option[T]): T = o.get

// `T` and `U` should be instantiated to `S`, not `into[S]`. Otherwise the
// closure parameter would have type `Option[into[S]]` before pickling and
// `Option[S @$into]` after unpickling.
def test = withOpt(f(res))

class D
def withOptD[U <: D](op: Option[U] ?=> String): String = op(using None)

// Here the instance is `S & D` (not `into[S] & D`)
def test2 = withOptD(f(res))

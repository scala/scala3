import language.experimental.captureChecking

trait IO:
  def println(s: String): Unit
def usingIO[R](op: IO^ => R): R = ???

case class Boxed[+T](unbox: T)

// The type arguments of `usingIO` are OK, but the capability passed
// to the callback in a box cannot be used or leaked there.
def test1() =
  val leaked = usingIO[(Boxed[IO^] => Unit) -> Unit](x => op => op(Boxed[IO^](x)))
  var saved: Boxed[IO^] | Null = null
  leaked(b => saved = b) // error

def test2() =
  val leaked = usingIO[(IO^ -> Unit) -> Unit](x => op => op(x)) // error

import language.experimental.captureChecking

trait IO:
  def println(s: String): Unit
def usingIO[R](op: IO^ => R): R = ???

case class Boxed[+T](unbox: T)

// The type arguments of `usingIO` are OK, but the capability passed
// to the callback in a box cannot be used there.
def test() =
  val leaked = usingIO[(Boxed[IO^] => Unit) -> Unit](x => op => op(Boxed[IO^](x)))
  leaked(b => b.unbox.println("boom")) // error

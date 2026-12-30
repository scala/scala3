package q
import caps.*
import p.*

def withConsole[R](op: (c: Console) => R): R =
  val c = new Console
  try op(c)
  finally c.closed = true

def test(o: Outer): Unit =
  val okPrimary: () -> o.Inner = () => new o.Inner(1)
  val okAux: () ->{o.c} o.Inner = () => new o.Inner()
  val badAux: () -> o.Inner = () => new o.Inner() // error

// Without the fix, `new o.Inner()` is treated as pure in separate compilation,
// so both files compile cleanly and running `q.Test` throws `RuntimeException: USE AFTER CLOSE`.
@main def Test(): Unit =
  val escaped: () -> Any = withConsole: c => // error
    val o = new Outer(c)
    () => new o.Inner()
  escaped()

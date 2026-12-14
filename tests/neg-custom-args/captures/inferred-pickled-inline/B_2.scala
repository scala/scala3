package q
import p.*

def test(f: File^): Unit =
  val ok: File^{f} = run(f)
  val bad: File^{} = run(f) // error // error

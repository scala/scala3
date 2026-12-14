package q
import p.*

def test(a: File^, b: File^): Unit =
  val c = C(a, b)
  val ok1: () ->{a} File^{a} = c.f
  val bad1: () ->{b} File^{b} = c.f // error
  val bad2: () -> File = c.f // error

  val c2 = C2(a, b)
  val ok2: () ->{a} File^{a} = c2.g
  val bad3: () ->{b} File^{b} = c2.g // error

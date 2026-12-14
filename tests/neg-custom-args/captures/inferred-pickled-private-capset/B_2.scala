package q
import p.*

def test(c: CapClass^) =
  val f1: () -> Int = NonCapObj.pubRC()     // error
  val b = new NonCapClass()
  val f2: () -> Int = b.pubRC()             // error
  val f3: () ->{c} Int = c.pubRC()
  val f4: () -> Int = c.pubRC()             // error

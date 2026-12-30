package p

def test(allowed: Int => Boolean): Unit =
  val t = new Trav:
    def traverse() = if allowed(1) then ()
  t.traverse()

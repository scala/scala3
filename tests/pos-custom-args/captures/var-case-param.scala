import caps.unsafe.untrackedCaptures

case class C(@untrackedCaptures var f: () => Unit)

def test(c: C^) =
  val C(g) = c
  val d = c.copy()
  g

import caps.*

// This file is checked before `S.scala`, which defines `S`. The result of
// the synthetic `S.apply` must still get the capture set of the new instance.
class P:
  def test: Int =
    val la = S("a")
    la.nextToken()
    la.tok

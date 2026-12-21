// SemanticDB of a typo beside a structural type
object A:
  val xs = List(1)
  val n = xs.lenght(0) // error
  def f(c: { def close(): Unit }) = c

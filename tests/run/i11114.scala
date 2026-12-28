// scalajs: --skip

@main def Test: Unit =
  def verify(x: Any): Unit =
    val n = x.getClass.getName
    assert(n == "scala.Tuple2$mcII$sp", n)
  def i = 42
  var j = 27
  verify((1, 1))
  verify((i, i))
  verify((j, j))
  verify(Tuple2.apply(1, 1))
  verify(new Tuple2(1, 1))

  import Tuple2.apply
  verify(apply(1, 4))

  import Tuple2.apply as t2
  verify(t2(1, 5))

  var count = 0
  assert({ count += 1; Tuple2 }.apply(1, 6).getClass.getName == "scala.Tuple2")
  assert(count == 1, count)

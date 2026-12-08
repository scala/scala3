object OrderingTests {
  final case class Pair(a: Int, b: Int)

  def apply(): Unit = {
    val byA = Ordering.by[Pair, Int](_.a)
    val byB = Ordering.by[Pair, Int](_.b)
    val orElseOrd = byA.orElse(byB)
    assert(orElseOrd.compare(Pair(1, 2), Pair(1, 3)) < 0)
    assert(orElseOrd.compare(Pair(2, 0), Pair(1, 99)) > 0)

    val orElseByOrd = byA.orElseBy[Int](_.b)
    assert(orElseByOrd.compare(Pair(1, 2), Pair(1, 3)) < 0)
    assert(orElseByOrd.compare(Pair(2, 0), Pair(1, 99)) > 0)

    // Calls the constructor of the anonymous class of `Ordering.on`
    val byLength = Ordering.Int.on[String](_.length)
    assert(byLength.compare("a", "bb") < 0)
  }
}

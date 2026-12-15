import scala.util.Sorting

object SortingTests {
  // `stableSort` inlines `sort`, which calls the specialized `mergeSort` variants and `booleanSort`.
  // Longer than 32 elements, so `mergeSort` merges rather than only doing an insertion sort.
  private val ints = (0 until 50).map(i => (i * 7919) % 50).toArray

  def apply(): Unit = {
    // A function rather than an `Ordering`, so that `sort` doesn't call `java.util.Arrays.sort`
    def check[T](a: Array[T], lt: (T, T) => Boolean): Unit = {
      Sorting.stableSort(a, lt)
      assert(a.toSeq.sliding(2).forall { case Seq(x, y) => !lt(y, x) }, a.toSeq)
    }
    check[Int](ints.clone(), _ < _)
    check[Long](ints.map(_.toLong), _ < _)
    check[Short](ints.map(_.toShort), _ < _)
    check[Byte](ints.map(_.toByte), _ < _)
    check[Char](ints.map(_.toChar), _ < _)
    check[Double](ints.map(_.toDouble), _ < _)
    check[Float](ints.map(_.toFloat), _ < _)
    check[Boolean](ints.map(_ % 2 == 0), (x, y) => !x && y)

    val bools = ints.map(_ % 3 == 0)
    Sorting.stableSort(bools)
    assert(bools.toSeq == bools.toSeq.sorted, bools.toSeq)
  }
}

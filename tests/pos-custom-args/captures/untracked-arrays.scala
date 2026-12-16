import language.experimental.separationChecking
import caps.unsafe.untrackedCaptures

class Table(@untrackedCaptures init: Array[Int], @untrackedCaptures val shared: Array[Int]):
  @untrackedCaptures private val elems: Array[Int] = new Array[Int](10)
  @untrackedCaptures private var table: Array[String] = new Array[String](10)
  @untrackedCaptures private var cache: Array[Int] | Null = null

  def set(i: Int, x: Int) =
    init(i) = x
    shared(i) = x
    elems(i) = x
    this.elems(i) += x
    table(i) = x.toString

  def setCache(i: Int, x: Int) =
    if cache != null then cache.asInstanceOf[Array[Int]](i) = x

object Table:
  @untrackedCaptures val global: Array[Int] = new Array[Int](10)

def test(t: Table) =
  t.shared(0) = 1
  Table.global(0) = 1

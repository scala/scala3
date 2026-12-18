import language.experimental.separationChecking
import caps.unsafe.untrackedCaptures

class Ref extends caps.Mutable:
  private var x = 0
  update def update(i: Int, y: Int): Unit = x = y

class Table(@untrackedCaptures val ref: Ref, val tracked: Array[Int]):
  @untrackedCaptures val elems: Array[Int] = new Array[Int](10)
  @untrackedCaptures val nested: Array[Array[Int]] = new Array[Array[Int]](10)

  def set(i: Int, x: Int, param: Array[Int]) =
    elems(i) = x         // ok
    param(i) = x         // error, not a field
    tracked(i) = x       // error, not @untrackedCaptures
    val alias = elems
    alias(i) = x         // error, updated through a local alias
    nested(i)(0) = x     // error, the inner array is not stored in a field
    ref(i) = x           // error, not an array

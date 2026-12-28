import language.experimental.captureChecking
import language.experimental.separationChecking

// A recursive call of a local method that uses a capability hidden by a previous
// definition should not be a separation failure. The call accesses nothing that
// the method body does not already access directly.

def test1(io: Object^) =
  val arr: Array[Int]^ = new Array[Int](10)
  def go(x: Int): Unit =
    if x < 10 then
      arr(x) = x
      go(x + 1)
  go(1)

def test2(io: Object^) = // read access only
  val arr: Array[Int]^ = new Array[Int](10)
  def go(x: Int): Unit =
    if x < 10 then
      println(arr(x))
      go(x + 1)
  go(1)

def test3(io: Object^) = // inferred type of arr
  val arr = new Array[Int](10)
  def go(x: Int): Unit =
    if x < 10 then
      arr(x) = x
      go(x + 1)
  go(1)

def test4(io: Object^) = // recursive method nested in another method
  val arr: Array[Int]^ = new Array[Int](10)
  def foo =
    def go(x: Int): Unit =
      if x < 10 then
        arr(x) = x
        go(x + 1)
    go(1)

def test5(io: Object^) = // recursive method nested in a closure
  val arr: Array[Int]^ = new Array[Int](10)
  val foo = () =>
    def go(x: Int): Unit =
      if x < 10 then
        arr(x) = x
        go(x + 1)
    go(1)

class C(io: Object^): // recursive class member
  val arr: Array[Int]^ = new Array[Int](10)
  def go(x: Int): Unit =
    if x < 10 then
      arr(x) = x
      go(x + 1)

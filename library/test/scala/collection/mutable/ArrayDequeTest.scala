package scala.collection.mutable

import org.junit.Test
import org.junit.Assert.*

import scala.annotation.nowarn
import scala.collection.SeqFactory
import scala.collection.immutable.List
import tools.AssertUtil.assertThrows

class ArrayDequeTest {

  @Test
  def apply: Unit = {
    val buffer = ArrayDeque.empty[Int]
    val standard = ArrayBuffer.empty[Int]

    def apply[U](f: Buffer[Int] => U) = {
      //println(s"Before: [buffer1=${buffer}; buffer2=${buffer2}]")
      assertEquals(f(standard), f(buffer))
      assertEquals(standard, buffer)
      assertEquals(standard.reverse, buffer.reverse)
    }

    apply(_.+=(1, 2, 3, 4, 5)): @nowarn("cat=deprecation")
    apply(_.prepend(6).prepend(7).prepend(8))
    apply(_.dropInPlace(2))
    apply(_.dropRightInPlace(3))
    apply(_.insert(2, -3))
    apply(_.insertAll(0, collection.Seq(9, 10, 11)))
    apply(_.insertAll(1, collection.Seq(12, 13)))
    apply(_.insertAll(0, collection.Seq(23, 24)))
    apply(_ ++= Seq(25, 26))
    apply(_.insertAll(3, collection.IndexedSeq(18, 33)))
    apply(_.remove(2))
    apply(_.prependAll(collection.Seq(14, 15, 16, 17)))
    apply(_.remove(1, 5))
    apply(_.prependAll(Seq.tabulate(100)(identity)))
    apply(b => b.insertAll(b.length - 5, collection.Seq.tabulate(10)(identity)))
    buffer.trimToSize()
    apply(_.addAll(collection.Seq.tabulate(100)(identity)))
    apply(_.addAll(collection.Iterator.tabulate(100)(identity)))
    apply(_.addAll(collection.immutable.Vector.tabulate(10)(identity)))

    (-100 to 100) foreach {i =>
      assertEquals(standard.splitAt(i), buffer.splitAt(i))
    }

    for {
      i <- -100 to 100
      j <- -100 to 100
    } {
      assertEquals(standard.slice(i, j), buffer.slice(i, j))
      if (i > 0 && j > 0) assertEquals(List.from(standard.sliding(i, j)), List.from(buffer.sliding(i, j)))
    }
  }

  @Test
  def queueBounds(): Unit = {
    import scala.collection.mutable.Queue

    val xs = Queue.empty[Int]
    assertEquals("Queue()", xs.toString)

    val a = xs.toArray
    assertEquals(0, a.length)

    xs.insert(0, 0)
    assertEquals(Queue(0), xs)
  }

  @Test
  def copyToArrayOutOfBounds(): Unit = {
    val target = Array[Int]()
    assertEquals(0, collection.mutable.ArrayDeque(1, 2).copyToArray(target, 1, 0))
  }

  @Test
  def insertsWhenResizeIsNeeded(): Unit = {
    val arrayDeque = ArrayDeque.from(Array.range(0, 15))
    arrayDeque.insert(1, -1)
    assertEquals(ArrayDeque(0, -1, 1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14), arrayDeque)
  }

  @Test
  def insertAll(): Unit = {
    var a = ArrayDeque(0, 1)
    a.insertAll(1, Seq(2))
    assertEquals(ArrayDeque(0, 2, 1), a)
    a = ArrayDeque(0, 1)
    a.insertAll(2, Seq(2))
    assertEquals(ArrayDeque(0, 1, 2), a)
    var q = Queue(0, 1)
    q.patchInPlace(1, Seq(2), 0)
    assertEquals(Queue(0, 2, 1), q)
    q = Queue(0, 1)
    q.patchInPlace(2, Seq(2), 0)
    assertEquals(Queue(0, 1, 2), q)
  }

  @Test
  def sliding(): Unit = ArrayDequeTest.genericSlidingTest(ArrayDeque, "ArrayDeque")


  class PeekingArrayDeque[C](initialSize: Int = ArrayDeque.DefaultInitialSize) extends ArrayDeque[C](initialSize) {
    def capacity = array.length
  }

  @Test
  def trimToSize(): Unit = {
    val a = new PeekingArrayDeque().addAll(0 to 255)

    a.trimToSize()  // Can't shrink
    assertEquals(256, a.capacity)
    a.remove(0)
    assertEquals(256, a.capacity)
    a.trimToSize()
    assertEquals(255, a.capacity)
  }

  @Test
  def fillsArrayCompletely(): Unit = {
    val a = new PeekingArrayDeque[Int](8)
    a ++= Seq(2, 3, 4, 5, 6, 7)
    a.prepend(1).prepend(0) // wraps around the end of the array
    assertEquals(8, a.capacity)
    assertEquals(ArrayDeque(0, 1, 2, 3, 4, 5, 6, 7), a)
    assertEquals(7, a.remove(7))
    a.insert(1, 10)
    assertEquals(ArrayDeque(0, 10, 1, 2, 3, 4, 5, 6), a)
    assertEquals(8, a.capacity)
    assertEquals(List(0, 10, 1, 2, 3, 4, 5, 6), a.clone().toList)
    a += 7
    assertEquals(ArrayDeque(0, 10, 1, 2, 3, 4, 5, 6, 7), a)
    assertEquals(16, a.capacity)
  }

  @Test
  def exactlySizedArrays(): Unit = {
    // Arrays whose length is not a power of two are used like in ArrayBuffer, without wrapping around
    val a = new PeekingArrayDeque[Int](5)
    a ++= Seq(1, 2, 3, 4, 5)
    assertEquals(5, a.capacity)
    assertEquals(5, a.remove(4))
    a.insert(1, 10) // shifts the suffix instead of wrapping
    assertEquals(ArrayDeque(1, 10, 2, 3, 4), a)
    assertEquals(5, a.capacity)
    a.remove(4)
    a.prepend(0) // moves the elements to a power-of-two array, where they can wrap
    assertEquals(ArrayDeque(0, 1, 10, 2, 3), a)
    assertEquals(16, a.capacity)
  }

  @Test
  def sortWrapped(): Unit = {
    val a = new ArrayDeque[Int](8)
    a ++= Seq(5, 3, 1)
    a.prependAll(Seq(4, 2)) // wraps around the end of the array
    assertEquals(ArrayDeque(1, 2, 3, 4, 5), a.sortInPlace())
  }

  @Test
  def sameAsArrayBuffer(): Unit = {
    val rnd = new scala.util.Random(42)
    for (round <- 0 until 2000) {
      val d = new PeekingArrayDeque[Int](rnd.nextInt(5))
      val b = ArrayBuffer.empty[Int]
      val ops = ArrayBuffer.empty[String]
      def step(name: String)(f: Buffer[Int] => Any): Unit = {
        ops += name
        val expected = f(b)
        val actual = f(d)
        assertEquals(s"$name after ${ops.mkString("; ")}", expected, actual)
        assertEquals(s"after ${ops.mkString("; ")}", b, d)
        assertTrue(d.length <= d.capacity)
      }
      for (_ <- 0 until (if (round % 10 == 0) 600 else 60)) {
        val n = b.length
        val x = rnd.nextInt(100)
        val xs = List.fill(rnd.nextInt(6))(rnd.nextInt(100))
        rnd.nextInt(12) match {
          case 0 | 1 | 2 => step(s"+= $x")(_ += x)
          case 3 | 4 | 5 => step(s"prepend $x")(_.prepend(x))
          case 6 => val i = rnd.nextInt(n + 1); step(s"insert $i $x")(_.insert(i, x))
          case 7 => val i = rnd.nextInt(n + 1); step(s"insertAll $i $xs")(_.insertAll(i, if (rnd.nextBoolean()) xs else xs.iterator))
          case 8 => step(s"prependAll $xs")(_.prependAll(xs))
          case 9 => step(s"addAll $xs")(_.addAll(if (rnd.nextBoolean()) xs.toVector else xs.iterator))
          case 10 => if (n > 0) { val i = rnd.nextInt(n); val c = rnd.nextInt(n - i + 1); step(s"remove $i $c")(_.remove(i, c)) }
          case 11 => if (n > 0) { val r = rnd.nextBoolean(); if (rnd.nextBoolean()) step(s"removeHead $r")(bb => if (bb eq d) d.removeHead(r) else b.remove(0)) else step(s"removeLast $r")(bb => if (bb eq d) d.removeLast(r) else b.remove(n - 1)) }
        }
      }
    }
  }

  @Test def `iterators slice like List`: Unit = {
    val linear = ArrayDeque(1, 2, 3, 4, 5)
    val wrapped = new PeekingArrayDeque[Int](8)
    wrapped ++= Seq(4, 5)
    wrapped.prependAll(Seq(1, 2, 3)) // wraps around the end of the array
    assertEquals(8, wrapped.capacity)
    for (d <- List(linear, wrapped); i <- -1 to 6; j <- -1 to 6; k <- -1 to 6) {
      def check(expected: List[Int], it: => Iterator[Int]): Unit = {
        assertEquals(s"drop $i", expected.drop(i), it.drop(i).toList)
        assertEquals(s"take $i", expected.take(i), it.take(i).toList)
        assertEquals(s"slice $i $j", expected.slice(i, j), it.slice(i, j).toList)
        assertEquals(s"drop $i slice $j $k", expected.drop(i).slice(j, k), it.drop(i).slice(j, k).toList)
        assertEquals(s"slice $i $j drop $k", expected.slice(i, j).drop(k), it.slice(i, j).drop(k).toList)
        assertEquals(s"slice $i $j knownSize", expected.slice(i, j).size, it.slice(i, j).knownSize)
      }
      check(List(1, 2, 3, 4, 5), d.iterator)
      check(List(5, 4, 3, 2, 1), d.reverseIterator)
    }
  }

  @Test def `head of empty throws NoSuchElement`: Unit =
    assertThrows[NoSuchElementException](ArrayDeque.empty[Int].head, _.endsWith("head of empty ArrayDeque"))

  @Test def `last of empty throws NoSuchElement`: Unit =
    assertThrows[NoSuchElementException](ArrayDeque.empty[Int].last, _.endsWith("last of empty ArrayDeque"))

  @Test def `sliding throws on shrink`: Unit = {
    val sut = ArrayDeque.from(1 to 10)
    val it = sut.sliding(size = 2, step = 1)
    assertTrue(it.hasNext)
    assertEquals(2, it.next().size)
    sut.clear()
    assertThrows[java.util.ConcurrentModificationException](it.hasNext)
  }

  @Test def `sliding throws on grow`: Unit = {
    val sut = ArrayDeque.from(1 to 10)
    val it = sut.sliding(size = 2, step = 1)
    assertTrue(it.hasNext)
    assertEquals(2, it.next().size)
    sut.addOne(100)
    assertThrows[java.util.ConcurrentModificationException](it.hasNext)
  }

  @Test
  def prependAllViewOfItself(): Unit = {
    for (initialSize <- List(4, 16)) {
      val d = new ArrayDeque[Int](initialSize)
      d ++= List(1, 2, 3)
      d.prependAll(d.view.map(_ * 10))
      assertEquals(List(10, 20, 30, 1, 2, 3), d.toList)
    }
  }

  @Test
  def prependAllWrappingAround(): Unit = {
    // An iterator need not advance in `copyToArray`
    val src = new scala.collection.AbstractIterable[Int] {
      override def knownSize = 3
      def iterator = new scala.collection.AbstractIterator[Int] {
        private val it = List(7, 8, 9).iterator
        def hasNext = it.hasNext
        def next() = it.next()
        override def copyToArray[B >: Int](dest: Array[B], start: Int, len: Int): Int = List(7, 8, 9).copyToArray(dest, start, len)
      }
    }
    val d = new ArrayDeque[Int](8)
    d ++= List(1, 2, 3)
    d.removeHead()
    d.prependAll(src)
    assertEquals(List(7, 8, 9, 2, 3), d.toList)
  }

  @Test
  def insertAllItself(): Unit = {
    for (idx <- 1 to 3) {
      val d = ArrayDeque(1, 2, 3, 4)
      val b = ArrayBuffer(1, 2, 3, 4)
      d.insertAll(idx, d)
      b.insertAll(idx, b)
      assertEquals(b, d)
    }
  }
}

object ArrayDequeTest {

  // tests scala/bug#11047
  def genericSlidingTest(factory: SeqFactory[ArrayDeque], collectionName: String): Unit = {
    for (i <- 0 to 40; j <- 1 to 40; k <- 1 to 40) {
      val range = 0 until i
      val other = factory.from(range)
      val iterableSliding = range.sliding(j, k).to(Seq)
      val otherSliding = other.sliding(j, k).to(Seq)
      assert(iterableSliding == otherSliding,
        s"""Iterable.from($range)).sliding($j,$k) differs from $collectionName.from($range)).sliding($j,$k)
            |Iterable yielded: $iterableSliding
            |$collectionName yielded: $otherSliding
            |""".stripMargin
      )
    }

    // scala/bug#11440
    assertEquals(0, factory.empty[Int].sliding(1).size)

    // no general mutation check
    locally {
      val sut = factory.from(1 to 2)
      val it = sut.sliding(size = 2, step = 1)
      sut(1) = 100
      assertTrue(it.hasNext)
      assertEquals(1, it.size)
    }
  }

}

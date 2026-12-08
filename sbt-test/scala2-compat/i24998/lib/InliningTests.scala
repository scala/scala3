import scala.collection.StrictOptimizedIterableOps
import scala.util.control.TailCalls._

// Each test inlines a standard library method that refers to a private member, or to the body of a lambda,
// that has a different name or signature in the Scala 3 standard library
object InliningTests {
  def apply(): Unit = {
    iteratorEmptyTest()
    toBooleanTest()
    tailCallsTest()
    listPartitionTest()
    strictOptimizedPartitionTest()
    groupByTest()
  }

  // Reads the private field `_empty` of `object Iterator`
  def iteratorEmptyTest() = {
    assert(!Iterator.empty[Int].hasNext)
  }

  // Calls the private `toBooleanImpl` of `StringOps`
  def toBooleanTest() = {
    assert("true".toBoolean)
    assert(!"FALSE".toBoolean)
  }

  // Calls the bodies of the lambdas in `TailRec.map` and `TailRec.flatMap`
  def tailCallsTest() = {
    assert(done(1).map(_ + 1).result == 2)
    assert(done(1).flatMap(x => done(x + 1)).result == 2)
    assert(tailcall(done(1)).flatMap(x => done(x + 1)).flatMap(x => done(x * 2)).result == 4)
  }

  // Calls the private accessor of `TupleOfNil` in `object List`
  def listPartitionTest() = {
    assert(List.empty[Int].partition(_ > 0) == ((Nil, Nil)))
  }

  // Calls the bodies of the lambdas in `StrictOptimizedIterableOps.partition` and `partitionMap`
  def strictOptimizedPartitionTest() = {
    assert(new Bag(1, -2, 3).partition(_ > 0) == ((List(1, 3), List(-2))))
    val (lefts, rights) = new Bag(1, -2, 3).partitionMap(x => if (x > 0) Left(x) else Right(x.toString))
    assert(lefts == List(1, 3) && rights == List("-2"))
  }

  // Calls the body of the lambda in `IterableOps.groupBy`
  def groupByTest() = {
    assert(new Bag(1, 2, 3).groupBy(_ % 2) == Map(1 -> List(1, 3), 0 -> List(2)))
  }

  // The inliner only inlines a statically resolved callee. Calls on standard library collections often aren't,
  // as most of them aren't final, so a final collection inlines the standard library implementations instead
  final class Bag(elems: Int*) extends Iterable[Int] with StrictOptimizedIterableOps[Int, Iterable, Iterable[Int]] {
    def iterator: Iterator[Int] = elems.iterator
    // Keeps the closure that `partitionMap` passes to `foreach` from being inlined away
    @noinline override def foreach[U](f: Int => U): Unit = elems.foreach(f)
    override def partition(p: Int => Boolean): (Iterable[Int], Iterable[Int]) = super.partition(p): @inline
    override def partitionMap[A1, A2](f: Int => Either[A1, A2]): (Iterable[A1], Iterable[A2]) = super.partitionMap(f): @inline
    override def groupBy[K](f: Int => K): Map[K, Iterable[Int]] = super.groupBy(f): @inline
  }
}

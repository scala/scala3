/** Test for uniform Tuple.apply
 *
 *  Tuple.apply: uniform construction for any arity with type preservation
 */
object Test extends App {

  // === APPLY TESTS ===
  println("=== Tuple.apply tests ===")

  // Arity 0
  val t0 = Tuple()
  assert(t0 == EmptyTuple)
  println(s"Tuple() = $t0")

  // Arity 1
  val t1 = Tuple(42)
  assert(t1 == Tuple1(42))
  println(s"Tuple(42) = $t1")

  // Arity 2
  val t2 = Tuple(1, "hello")
  assert(t2 == (1, "hello"))
  println(s"Tuple(1, hello) = $t2")

  // Arity 3
  val t3 = Tuple(1, "a", 3.14)
  assert(t3 == (1, "a", 3.14))
  println(s"Tuple(1, a, 3.14) = $t3")

  // Arity 22 (max specialized)
  val t22 = Tuple(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22)
  assert(t22.productArity == 22)
  println(s"Tuple(1..22) arity = ${t22.productArity}")

  // Arity 23 (TupleXXL)
  val t23 = Tuple(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
  assert(t23.productArity == 23)
  println(s"Tuple(1..23) arity = ${t23.productArity}")

  // === TYPE PRESERVATION TESTS ===
  println("=== Type preservation tests ===")

  // Verify types are preserved (these would fail to compile if types were wrong)
  val check0: EmptyTuple = t0
  val check1: Tuple1[Int] = t1
  val check2: (Int, String) = t2
  val check3: (Int, String, Double) = t3

  println("Type preservation: OK")

  // === UNAPPLY TESTS ===
  println("=== Tuple.unapply tests ===")

  // EmptyTuple
  EmptyTuple match
    case Tuple() => println("EmptyTuple: OK")

  // Tuple1 - typed extraction
  Tuple1(42) match
    case Tuple(x) =>
      val check: Int = x
      println(s"Tuple1: $x (typed Int)")

  // Tuple2 - typed extraction
  (1, "hello") match
    case Tuple(a, b) =>
      val checkA: Int = a
      val checkB: String = b
      println(s"Tuple2: $a, $b (typed)")

  // Tuple3 - typed extraction
  (1, "a", 3.14) match
    case Tuple(a, b, c) =>
      val checkA: Int = a
      val checkB: String = b
      val checkC: Double = c
      println(s"Tuple3: $a, $b, $c (typed)")

  // Abstract Tuple - unapplySeq fallback
  println("=== Abstract Tuple (unapplySeq) ===")
  def describe(tuple: Tuple): String = tuple match
    case Tuple() => "empty"
    case Tuple(value) => s"one: $value"
    case Tuple(first, second) => s"two: $first, $second"
    case Tuple(first, second, third) => s"three: $first, $second, $third"
    case _ => "other"

  def arityOfTwentyThree(tuple: Tuple): Int = tuple match
    case Tuple(_, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _, _) => 23
    case _ => -1

  def nonEmptyArity(tuple: NonEmptyTuple): Int = tuple match
    case Tuple(_, _) => 2
    case _ => -1

  assert(describe(EmptyTuple) == "empty")
  assert(describe(Tuple(1)) == "one: 1")
  assert(describe((1, "hello")) == "two: 1, hello")
  val abstractNonEmpty: NonEmptyTuple = (1, "hello")
  assert(describe(abstractNonEmpty) == "two: 1, hello")
  assert(nonEmptyArity(abstractNonEmpty) == 2)
  assert(describe((1, "hello", 3.14)) == "three: 1, hello, 3.14")
  assert(arityOfTwentyThree(t23) == 23)
  println("Abstract Tuple unapplySeq: OK")

  // Elements bound by a sequence wildcard
  def split(tuple: Tuple): (Any, Seq[Any]) = tuple match
    case Tuple(head, rest*) => (head, rest)
    case _ => (null, Nil)
  assert(split((1, "a", 2.5)) == (1, Seq("a", 2.5)))
  assert(split(Tuple1(1)) == (1, Nil))
  assert(split(EmptyTuple) == (null, Nil))

  def elements(tuple: Tuple): Seq[Any] = tuple match
    case Tuple(xs*) => xs
  assert(elements((1, "a")) == Seq(1, "a"))
  assert(elements(EmptyTuple) == Nil)
  assert(elements(t23) == (1 to 23))

  // Arguments are evaluated once each, from left to right
  val evaluated = collection.mutable.ListBuffer.empty[Int]
  def next(i: Int): Int = { evaluated += i; i }
  assert(Tuple(next(1), next(2), next(3)) == (1, 2, 3))
  assert(evaluated.toList == List(1, 2, 3))

  // Also with more than 22 elements, where `Tuple(...)` is a macro
  evaluated.clear()
  val t23Evaluated = Tuple(next(1), next(2), next(3), next(4), next(5), next(6), next(7), next(8), next(9), next(10), next(11), next(12), next(13), next(14), next(15), next(16), next(17), next(18), next(19), next(20), next(21), next(22), next(23))
  assert(t23Evaluated.toList == (1 to 23).toList)
  assert(evaluated.toList == (1 to 23).toList)

  val t23Mixed = Tuple(1, "a", 2L, 'c', true, 1.5, 2, "b", 3L, 'd', false, 2.5, 3, "c", 4L, 'e', true, 3.5, 4, "d", 5L, 'f', false)
  val t23Second: String = t23Mixed(1)
  assert(t23Second == "a" && t23Mixed(22) == false)

  println("=== All tests passed ===")
}

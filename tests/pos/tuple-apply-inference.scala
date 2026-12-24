// `Tuple(...)` infers the same element types as a tuple literal `(...)`

def literals(): Unit =
  var pair = Tuple(1, "a")
  pair = Tuple(2, "b")
  val pairType: (Int, String) = pair

  var triple = Tuple(1, 'c', true)
  triple = Tuple(2, 'd', false)

def termRefs(s: String, n: Int): Unit =
  var t = Tuple(s, n)
  t = Tuple("other", 0)

def unions(c: Boolean): Unit =
  var t = Tuple(if c then 1 else 2, "a")
  t = Tuple(3, "b")

def collections(): Unit =
  val buf = scala.collection.mutable.ArrayBuffer(Tuple(1, "a"))
  buf += Tuple(2, "b")

def expectedTypes(): Unit =
  val widened: (Long, Int) = Tuple(1, 2)
  val singletons: (1, "a") = Tuple(1, "a")
  val lambdas: (Int => Int, String) = Tuple(x => x + 1, "a")
  val one: Tuple1[Long] = Tuple(1)

def etaExpansion(): Unit =
  val mk: (Int, String) => (Int, String) = Tuple.apply
  // `Tuple.unapply` is overloaded: the empty-tuple extractor needs its type
  val emptyExtractor: EmptyTuple => true = Tuple.unapply
  val emptyExtractorLambda = Tuple.unapply(_: EmptyTuple)

inline def pair[A, B](a: A, b: B) = Tuple(a, b)
val fromInline: (Int, String) = pair(1, "a")

def xxl(): Unit =
  var t23 = Tuple(1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
  t23 = Tuple(0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0)
  val t23Type: (Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int) = t23

def xxlHeterogeneous(): Unit =
  var t23 = Tuple(1, "a", 2L, 'c', true, 1.5, 2, "b", 3L, 'd', false, 2.5, 3, "c", 4L, 'e', true, 3.5, 4, "d", 5L, 'f', false)
  t23 = Tuple(0, "", 0L, ' ', false, 0.0, 0, "", 0L, ' ', false, 0.0, 0, "", 0L, ' ', false, 0.0, 0, "", 0L, ' ', false)
  val t23Type: (Int, String, Long, Char, Boolean, Double, Int, String, Long, Char, Boolean, Double, Int, String, Long, Char, Boolean, Double, Int, String, Long, Char, Boolean) = t23

def xxlUnions(c: Boolean, s1: String, s2: String): Unit =
  var ints = Tuple(if c then 1 else 2, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
  ints = Tuple(3, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
  var strings = Tuple(if c then s1 else s2, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
  strings = Tuple("x", 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
  var mixed = Tuple(if c then 1 else "a", 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
  mixed = Tuple(2, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)
  mixed = Tuple("b", 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23)

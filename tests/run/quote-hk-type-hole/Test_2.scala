class Impl extends Foo:
  type Bar = String
  type Baz[A] = List[A]

@main def Test =
  println("== basic")
  println(hkArg[Option[String]])
  println(hkArg[List[Int]])
  println(hkArg[Int])
  println(hkApplied[Option[String]])
  println(hkExact[List[Int]])
  println(hkExact[Option[Int]])
  println(hkExact[String])
  println(hkExact[Map[Int, String]])
  val foo: Foo { type Baz[A] = List[A] } = new Impl
  println(hkMember(foo))
  println(hkMember(new Impl))
  println("== expr")
  println(exprHole(Option(1)))
  println(exprHole(List("a")))
  println(exprHole(1))
  println(exprApply(idf(Option(1))))
  println(exprApply(Option(1)))
  println(exprAscribed((Option(1), 1)))
  println(exprAscribed((1, 1)))
  println("== anykind")
  println(kindOf[Option])
  println(kindOf[Either])
  println(kindOf[Int])

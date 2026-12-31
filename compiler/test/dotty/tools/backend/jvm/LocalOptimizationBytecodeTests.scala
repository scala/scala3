package dotty.tools.backend.jvm

import org.junit.Test

class LocalOptimizationBytecodeTests extends OptimizationBytecodeTest {
  override def initCtx = {
    val ctx = super.initCtx
    ctx.setSetting(ctx.settings.opt, true)
  }

  // Ensures we recognize Predef$ boxing methods
  @Test def boolean2BooleanIsNonNull =
    assertEquivalence(
      "true",
      "inline def foo(x: java.lang.Boolean): Boolean = { x != null }; foo(b)",
      params = List("b: Boolean"),
      returnType = "Boolean"
    )

  // Ensure writing `case None` is as efficient as `case _` after `case Some`
  // This matters not only to avoid a null check in itself, but because the function may then be small enough to be inlineable
  @Test def patternMatchingOption =
    assertEquivalence(
      "if x.isInstanceOf[Some[Int]] then x.asInstanceOf[Some[Int]].value else 0",
      "x match { case Some(v) => v; case None => 0 }",
      params = List("x: Option[Int]"),
      returnType = "Int"
    )

  // Same but for List: `case Nil` should be as efficient as `case _` after `case _ :: _`
  @Test def patternMatchingList =
    assertEquivalence(
      "if x.isInstanceOf[`::`[Int]] then x.asInstanceOf[`::`[Int]].head else 0",
      "x match { case v :: _ => v; case Nil => 0 }",
      params = List("x: List[Int]"),
      returnType = "Int"
    )

  // Similar as the above, inspired by a compiler function
  @Test def patternMatchingLazyOfT =
    assertEquivalence(
      "if x.isInstanceOf[Lazy[?]] then x.asInstanceOf[Lazy[T]].value else x.asInstanceOf[T]",
      "x match { case l: Lazy[T] @unchecked => l.value; case t: T @unchecked => t }",
      extraSource = "class Lazy[T](val value: T)",
      params = List("x: Lazy[T] | T"),
      genericParams = List("T"),
      returnType = "T"
    )

  // Ensure pattern matching on case classes is efficient, see scala/scala3#27949
  @Test def patternMatchingCaseClass =
    assertEquivalence(
      "if (o.isInstanceOf[C]) { val c = o.asInstanceOf[C]; val x = c._1; val y = c._2; x + y } else { 42 }",
      "o match { case C(x, y) => x + y ; case _ => 42 }",
      extraSource = "case class C(x: Int, y: Int)",
      params = List("o: AnyRef"),
      returnType = "Int"
    )
  @Test def patternMatchingCaseClass2 =
    assertEquivalence(
      "if c != null then { val x = c._1; val y = c._2; x + y } else throw new MatchError(c)",
      "c match { case C(x, y) => x + y }",
      extraSource = "case class C(x: Int, y: Int)",
      params = List("c: C"),
      returnType = "Int"
    )
  @Test def patternMatchingCaseClass3 =
    assertEquivalence(
      "if c != null then { val x = c._1; val y = c._2; x + y } else throw new MatchError(c)",
      "c match { case C(x, y) => x + y }",
      extraSource = "case class C(x: Int, y: Int); type X = C",
      params = List("c: X"),
      returnType = "Int"
    )
  @Test def `match with exported unapply is deoptimized` =
    assertEquivalence(
      "if c != null then { val z = C.unapply(c); val x = z._1; val y = z._2; x + y } else throw new MatchError(c)",
      "c match { case C(x, y) => x + y }",
      extraSource =
        """|case class C(x: Int, y: Int)
           |object C { export D.unapply }
           |object D { def unapply(c: C): C = new C(c.x, 27) }
        """,
      params = List("c: C"),
      returnType = "Int"
    )
  @Test def `match with autotupling of tupled case element is semi-optimized` =
    assertEquivalence(
      """|if c != null then
         |  val t = c._1
         |  if t != null then
         |    val x = t._1
         |    val y = t._2
         |    return x + y
         |throw new MatchError(c)
      """,
      "c match { case C(x, y) => x + y }",
      extraSource = "case class C(t: (Int, Int))",
      params = List("c: C"),
      returnType = "Int"
    )
  // To test the tuple case, use a form that won't be specialized, so we don't have to also test specialization-related stuff
  @Test def patternMatchingTuple =
    assertEquivalence(
      "if (o.isInstanceOf[Tuple2[Int, AnyRef]]) { val t = o.asInstanceOf[Tuple2[Int, AnyRef]]; val x = t._1; val y = t._2; x + y.hashCode } else { 42 }",
      "o match { case (x, y) => x + y.hashCode ; case _ => 42 }",
      params = List("o: (Int, AnyRef) | Double"),
      returnType = "Int"
    )
}

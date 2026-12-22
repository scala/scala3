import scala.language.unsafeNulls

final abstract class ForcedRecompilationToken[T]
object ForcedRecompilationToken {
  implicit def default: ForcedRecompilationToken["abc"] = null
}

object x {
  abstract class GoodNoParens[T](implicit ev: ForcedRecompilationToken[T])
  trait GoodTrait[T]
}
type BadNoParens[T] = x.GoodNoParens[T]
export x.GoodNoParens as ExportedNoParens
export x.GoodTrait as ExportedTrait

object App {
  new BadNoParens {}
  new ExportedNoParens {}
  new ExportedTrait {}

  new BadNoParens() {}
  new ExportedNoParens() {}
  new x.GoodNoParens {}
  new x.GoodTrait {}
}

// Type arguments of an aliased parent are inferred from the expected type,
// as they are for a class parent (see i1803.scala)
object Infer {
  class C[T]
  type A[T] = C[T]
  type L[T] = C[List[T]]

  def f(x: C[Int]) = x
  f(new A {})
  val a: C[Int] = new A {}
  val l: C[List[Int]] = new L {}
  val g: x.GoodNoParens["abc"] = new ExportedNoParens {}
  val t: x.GoodTrait[Int] = new ExportedTrait {}
}

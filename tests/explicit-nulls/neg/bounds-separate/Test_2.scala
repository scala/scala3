class Test extends Bounds {
  val x1: String = ???
  val x2: String | Null = ???

  def g = {
    f1(x1)
    f1(x2)

    f2(x1) // error
    f2(x2) // error

    val n1: String = nullOf // error
    val n3: String | Null = nullOf
  }

  // Bounds in class definition is strictly checked
  class A[T >: Null <: AnyRef] {} // error: conflicting bounds Null <: ... <: AnyRef
}

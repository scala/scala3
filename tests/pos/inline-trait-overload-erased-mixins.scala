//> using options -language:experimental.inlineTraits

inline trait A[T, +F[_]]:
  def foo[U >: T](xs: List[U]): F[U] = ???
  def bar[U >: T](xs: List[U]): F[U] = foo(xs)

inline trait B[T] extends A[T, Option]

inline trait C[T] extends A[T, Seq]:
  def foo[U](xs: List[(T, U)]): Option[U] = ???

trait D[T] extends C[T], B[T]

package ext

extension (s: String)
  def :*: (i: Int): (String, Int) = (s, i)

val b = "foo" :*: 23

extension [A](a: A)
  def +:[B](l: List[B]): List[B] = ???

extension [A](using Ordering[A])(a: A)(using Numeric[A])
  def %:[E](e: E)(g: Int)(using DummyImplicit): Int = ???

extension (s: String)
  def ~:[T]: Option[T] = ???

package example

trait A { def foo: Int }
class B() extends A { def foo: Int = 2 }

trait Overloads[T] {
  def f(t: T): Int
  def f(s: String): Int
}
class OverridesEach extends Overloads[Int] { def f(t: Int): Int = t; def f(s: String): Int = s.length }

package example

trait A { def foo: Int }
class B() extends A { def foo: Int = 2 }

trait Overloads[T] {
  def f(t: T): Int
  def f(s: String): Int
}
class OverridesEach extends Overloads[Int] { def f(t: Int): Int = t; def f(s: String): Int = s.length }
class OverridesBoth extends Overloads[String] { override def f(s: String): Int = s.length }
abstract class OverloadsMiddle extends Overloads[String]
class OverridesGrandparent extends OverloadsMiddle { override def f(s: String): Int = s.length }
trait OverridesTrait extends Overloads[String] { override def f(s: String): Int = s.length }
class OverridesTraitAgain extends OverridesTrait { override def f(s: String): Int = s.length }
object OverridesAnonymous { val o: Overloads[String] = new Overloads[String] { override def f(s: String): Int = s.length } }

trait OverloadsMember { type T; def f(t: T): Int; def f(s: String): Int }
class OverridesMember extends OverloadsMember { type T = String; override def f(s: String): Int = s.length }

class OverridesJava extends com.javacp.Overloads[String] { override def f(s: String): Int = s.length }

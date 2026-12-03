package example

trait A/*<-example::A#*/ { def foo/*<-example::A#foo().*/: Int/*->scala::Int#*/ }
class B/*<-example::B#*/() extends A/*->example::A#*/ { def foo/*<-example::B#foo().*/: Int/*->scala::Int#*/ = 2 }

trait Overloads/*<-example::Overloads#*/[T/*<-example::Overloads#[T]*/] {
  def f/*<-example::Overloads#f().*/(t/*<-example::Overloads#f().(t)*/: T/*->example::Overloads#[T]*/): Int/*->scala::Int#*/
  def f/*<-example::Overloads#f(+1).*/(s/*<-example::Overloads#f(+1).(s)*/: String/*->scala::Predef.String#*/): Int/*->scala::Int#*/
}
class OverridesEach/*<-example::OverridesEach#*/ extends Overloads/*->example::Overloads#*/[Int/*->scala::Int#*/] { def f/*<-example::OverridesEach#f().*/(t/*<-example::OverridesEach#f().(t)*/: Int/*->scala::Int#*/): Int/*->scala::Int#*/ = t/*->example::OverridesEach#f().(t)*/; def f/*<-example::OverridesEach#f(+1).*/(s/*<-example::OverridesEach#f(+1).(s)*/: String/*->scala::Predef.String#*/): Int/*->scala::Int#*/ = s/*->example::OverridesEach#f(+1).(s)*/.length/*->java::lang::String#length().*/ }

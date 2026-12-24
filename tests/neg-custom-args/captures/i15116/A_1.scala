package test
class STR
class Foo(m: STR^)
class Bar(val m: STR^):
  val x = Foo(m)
trait Baz(val m: STR^):
  val x = Foo(m)
class Bar1(m: STR^):
  val x = Foo(m)
trait Baz2(m: STR^):
  val x = Foo(m)

package test
class STR
class Foo(m: STR^)
class Bar(val m: STR^):
  val x = Foo(m)   // ok, the inferred type is pickled
trait Baz(val m: STR^):
  val x = Foo(m)   // ok, the inferred type is pickled
class Bar1(m: STR^):
  val x = Foo(m)   // ok, the inferred type is pickled
trait Baz2(m: STR^):
  val x = Foo(m)   // ok, the inferred type is pickled

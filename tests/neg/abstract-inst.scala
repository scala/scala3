abstract class Foo
trait Bar
class Baz

def test =
  Foo()  // error
  Bar()  // error
  bar()  // error
  val x = Baz()
  println(Foo)  // error
  println(Bar)  // error

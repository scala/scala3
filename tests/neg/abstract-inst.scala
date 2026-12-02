abstract class Foo
trait Bar
class Baz

def test =
  Foo()  // error
  Bar()  // error
  bar()  // error
  Baz()

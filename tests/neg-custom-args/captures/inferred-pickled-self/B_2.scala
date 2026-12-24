package q
import p.*

def test(o: Outer) =
  class GoodSub extends o.Sub:
    self: GoodSub^{o.a} =>

  class BadSub extends o.Sub: // error
    self: BadSub^{o.a, o.b} =>

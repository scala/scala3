package client
import test.*

def testOk(b: Bar, bz: Baz, b1: Bar1^, bz2: Baz2^) =
  val _: Foo^{b.m} = b.x
  val _: Foo^{bz.m} = bz.x
  val _: Foo^{b1} = b1.x
  val _: Foo^{bz2} = bz2.x

def testErr(b: Bar, bz: Baz, b1: Bar1, bz2: Baz2) =
  val _: Foo = b.x   // error
  val _: Foo = bz.x  // error
  val _: Foo = b1.x  // error
  val _: Foo = bz2.x // error

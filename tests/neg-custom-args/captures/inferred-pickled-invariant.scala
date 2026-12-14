package p
import caps.*

class Ref extends Mutable:
  var x = 0

class Inv[X](val x: X)

def foo(x: Ref^): Inv[Ref^{x}] = Inv(x)

object A:
  def badMaybe(f: () => Ref^) = foo(f()) // error

  def badLocal() =
    val local = Ref()
    Inv[Ref^{local}](local) // error

  def badInvariantClosure(a: Ref^) =
    val local = a
    Inv[Ref^{local} -> Int]((x: Ref^{local}) => x.x) // error

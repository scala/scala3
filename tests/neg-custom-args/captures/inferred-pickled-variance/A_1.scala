package p
import caps.*

class Ref extends Mutable:
  var x = 0
  def get: Int = x
  update def put(y: Int): Unit = x = y

class PureFile

object A:
  def mkContravariant() =
    val local = Ref()
    (r: Ref^{local}) => r.get

  def mkContravariantFun() =
    val local = Ref()
    (f: () ->{local} Int) => f()

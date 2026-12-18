package p
import caps.*

class File extends Mutable:
  var x = 0

class Pair(val f: () => Int)

class MutSetter(val a: File^) extends Mutable:
  var cur = a
  var curPair = Pair(() => a.x)

package p
import caps.*

class File extends Mutable

class MutSetter(val a: File^) extends Mutable:
  var cur = a

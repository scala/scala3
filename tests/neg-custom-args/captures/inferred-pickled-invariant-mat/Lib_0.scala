package p
import caps.*

class File extends Mutable:
  var closed = false
  def read(): Int =
    if closed then throw new RuntimeException("USE AFTER CLOSE")
    42

class Box[T](var x: T) extends Mutable

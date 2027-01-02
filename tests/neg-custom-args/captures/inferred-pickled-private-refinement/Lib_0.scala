package p
import caps.*

class File extends Mutable:
  var closed = false
  def read(): Int =
    if closed then throw new RuntimeException("USE AFTER CLOSE")
    42

class Box[T](var x: T) extends Mutable

class PrivBox2(m1: File^, m2: File^):
  def get1: File^{m1} = m1
  def get2: File^{m2} = m2

class PrivBoxFn(m: () => File^):
  def get: () ->{m} File^ = m

def withFile[R](op: (f: File^) => R): R =
  val f = new File
  try op(f)
  finally f.closed = true

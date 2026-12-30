package p

class File:
  def read(): Int = 0

val x: File^ = File() // ok

// A use of `y` would be charged to the enclosing package object, which cannot be named
var y: File^ = File() // error

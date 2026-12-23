package p

class File:
  def read(): Int = 0

// A toplevel val with `any` in its type is tracked by itself.
val x: File^ = File()

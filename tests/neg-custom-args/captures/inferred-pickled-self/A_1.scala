package p

class File

class Outer(val a: File^, val b: File^, val c: File^):
  trait Base1:
    self: Base1^{a, b} =>

  trait Base2:
    self: Base2^{a, c} =>

  open class Sub extends Base1, Base2:
    val x = () => a

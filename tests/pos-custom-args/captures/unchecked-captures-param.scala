import annotation.unchecked.uncheckedCaptures
import caps.unsafe.untrackedCaptures

// On a `var` parameter of a class, @uncheckedCaptures applies to the field as well,
// so the field can be assigned like a variable in the body of the class.

class Param(@untrackedCaptures @uncheckedCaptures var op: () => String):
  def set(f: () => String): Unit = op = f

class Body:
  @untrackedCaptures @uncheckedCaptures var op: () => String = () => ""
  def set(f: () => String): Unit = op = f

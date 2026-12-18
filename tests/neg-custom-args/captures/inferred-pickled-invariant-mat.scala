package p
import caps.*

class Ref extends Mutable:
  var x = 0

class Box[T](var x: T) extends Mutable

class Outer extends Mutable:
  val box = Box(Ref())
  // Passes CheckCaptures cleanly, then MaterializeCaptures rejects the
  // foreign LocalCap (owned by `box`) in invariant position.
  val box2 = box // error: unpicklable capability in an invariant position

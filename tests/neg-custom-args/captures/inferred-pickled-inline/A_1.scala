package p
import caps.ExclusiveCapability

class File extends ExclusiveCapability

transparent inline def run(f: File^) =
  var x = f
  val g = () => x
  val r = g()
  r

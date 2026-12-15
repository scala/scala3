//> using options -Yexplicit-nulls

def meth: Array[Int] | Null = Array.tabulate(10)(identity)

def usage: Array[Int] =
  val res = meth
  if res == null then Array.empty[Int] else res

class Ref extends caps.Mutable:
  var x = 0

class IO extends caps.SharedCapability

def mkRef: (Ref^) | Null = Ref()
def mkIO: (IO^) | Null = IO()

def test() =
  val r = mkRef
  val io = mkIO
  val r1: (Object^{caps.any.only[caps.Unscoped]}) | Null = r
  val io1: (Object^{caps.any.only[caps.SharedCapability]}) | Null = io

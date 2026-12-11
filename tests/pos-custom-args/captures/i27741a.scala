import caps.*

class Ref extends Mutable:
  var x = 0

class Ref2 extends Mutable:
  var y = 0

class IO extends SharedCapability

def mkRef: (Ref^) | Null = Ref()
def mkIO: (IO^) | Null = IO()
def mkRefs(b: Boolean): (Ref^) | (Ref2^) = if b then Ref() else Ref2()

def test() =
  val r = mkRef
  val io = mkIO
  val rs = mkRefs(true)
  val r1: Object^{any.only[Unscoped]} | Null = mkRef
  val io1: Object^{any.only[SharedCapability]} | Null = mkIO
  val rs1: Object^{any.only[Unscoped]} = mkRefs(true)

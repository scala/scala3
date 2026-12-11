import caps.*

class Ref extends Mutable:
  var x = 0

class IO extends SharedCapability

def mkRef: (Ref^) | Null = Ref()
def mkIO: (IO^) | Null = IO()
def mkEither(b: Boolean, io: IO^): (Ref^) | (IO^{io}) = if b then Ref() else io

def test(io: IO^) =
  val r: Object^{any.only[SharedCapability]} | Null = mkRef          // error
  val i: Object^{any.only[Unscoped]} | Null = mkIO                   // error
  val e1: Object^{any.only[Unscoped]} = mkEither(true, io)      // error
  val e2: Object^{any.only[SharedCapability]} = mkEither(true, io) // error

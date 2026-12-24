package r
import p.*

def testCaptureErr(c: Counter^, h: Holder^) =
  val _: Ref^{} = c.count           // error
  val _: Ref^{} = c.blockCount      // error
  val _: () -> Unit = c.incr        // error
  val _: () ->{c.rd} Unit = c.incr  // error
  val _: () -> Int = c.read         // error
  val _: Ref^{} = h.alias           // error
  val _: () -> Int = h.roAlias      // error

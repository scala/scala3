package q
import p.*

// Compiled WITHOUT capture checking against CC-compiled TASTy with materialized inferred types
def useFromNonCC(c: Counter, h: Holder, f: File, o: Outer) =
  c.incr()
  val _: Int = c.read()
  val _: PrivBox = h.priv
  val _: File = h.pub.a
  val _: File = h.pub.b
  O.mk1(f).get(f)
  val _ = O.l
  class Sub2 extends o.Sub
  val s = new Sub2
  val _: File = s.x()
  val _: Ref = O.mkFresh()()

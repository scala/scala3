package q
import p.*

def test(h: Holder) =
  val _: PrivBox^{h.f1} = h.priv
  val _: File^{h.priv} = h.priv.get
  val _: PrivBox = h.priv // error

  val _: File^{h.f1} = h.pub.a
  val _: File^{h.f2} = h.pub.b
  val _: File^{h.f2} = h.pub.a // error
  val _: File = h.pub.a // error

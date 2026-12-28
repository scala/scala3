// The self type alias kept for capture checking must survive
// the copying of a local object into an extension method.
class M(val t: Int) extends AnyVal:
  def o =
    object X:
      override def toString = t.toString
    () => X

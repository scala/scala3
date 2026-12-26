import language.experimental.captureChecking
import language.experimental.modularity

class C(tracked val i: Integer)
class M(tracked val s: String | Null)
class N[T](tracked val t: T)

def none: Null = null

object Test:
  // The arguments are unstable, so the refinements of the created instances
  // refer to skolems.
  val c = new C(1).getClass
  val n = new N(new N(new M(none)))

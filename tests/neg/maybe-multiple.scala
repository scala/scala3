//> using options -Yexplicit-nulls
import language.experimental.errorHandling
def Test =
  val s: String? = "a"   // ok
  val s2: (String?)? = s // error


//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// The erasure of maybe types must be the same in every context: inside and
// outside the scope of an opaque type, and inside an `unsafeNulls` scope.

object Scope:
  opaque type O = String
  trait T1 { def m(x: O?): O? }
  class InScope extends T1 { def m(x: O?): O? = x }

object Outside:
  import Scope.O
  class Impl extends Scope.T1 { def m(x: O?): O? = x }

trait Base { def m(x: String?): String? }

object Unsafe:
  import scala.language.unsafeNulls
  class Impl extends Base { def m(x: String?): String? = x }

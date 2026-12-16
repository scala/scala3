//> using options -Yexplicit-nulls
import language.experimental.errorHandling

def a(x: (Int ? String) | Null) = x match { case Err(e) => 1; case _ => 0 }   // MatchError: OrType(...) at PatternMatcher.scala:961
def b(x: Null) = x match { case Err(_) => 1; case _ => 0 }                     // MatchError: TypeRef(..., class Null)
def c(m: Option[String]?) = m match
  case x: Option[?] => x match { case Ok(y) => y; case _ => null }               // AssertionError: method get in trait Maybe (Erasure.scala:678)
  case null => null
enum Box[A] { case MB extends Box[Int ? String] }
def d[A](b: Box[A], x: A) = b match
  case Box.MB => x match { case Err(s) => 1; case _ => 0 }                       // MatchError: TypeRef(NoPrefix, type A)
trait HasGet { def get: String }
def e(x: (Int?) & HasGet): Int = x match { case Ok(n) => n; case null => 0 }     // Found: (n : String), Required: Int

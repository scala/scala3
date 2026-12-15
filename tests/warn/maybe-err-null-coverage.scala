//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// `Err(p)` covers the `null` value of a maybe type only if `p` matches `null`.

object Never { def unapply(n: Null): Boolean = false }

def f(x: Int?): Int = x match // warn: match may not be exhaustive
  case Ok(n) => n
  case Err(Never()) => -1

def r(x: Int ? (String | Null)) = x match
  case Err(s: String) => 1
  case null => 2 // reachable
  case Ok(n) => 3

def wild[E](x: Int ? E): Int = x match // no warning
  case Ok(n) => n
  case Err(_) => 0

def bound[E](x: Int ? E): Int = x match // no warning
  case Ok(n) => n
  case Err(e) => 0

def nullErr(x: Int?): Int = x match // no warning
  case Ok(n) => n
  case Err(null) => 0

//> using options -Yexplicit-nulls
import language.experimental.errorHandling
import language.future


def Test[T](x: T) =
  x match
    case y: String? => println(y)       // warn unmatchable
    case _ =>
  // `String?` erases to `String`, so the type test is exact, and it does not
  // match `null`, so the fallback case is reachable.
  Ok(x) match
    case y: String? => println(y)
    case _ =>
  // `Int?` and `String ? Int` erase to `Object`, so the type tests are unchecked.
  Ok(x) match
    case y: Int? => println(y)          // warn typetest
    case _ =>
  Ok(x) match
    case y: (String ? Int) => println(y) // warn typetest
    case _ =>
  x match
    case y: Option[String] => println(y)// warn typetest // warn unmatchable
    case _ =>
  Some(x) match
    case y: Option[String] => println(y)// warn typetest
    case _ =>                           // warn unreachable

def self(s: String?) = s match
  case y: String? => println(y)
  case _ =>                             // reachable: `null`

// Type tests against the result type of a maybe type. `Ok` values of `T ? E`
// are represented by values of `T`, so these tests can succeed.
def payload(m: Option[String]?) = m match
  case x: Option[?] => 1
  case null => 2

def boxed(m: Int?) = m match
  case n: Int => n
  case null => 0

def disjoint(m: Int ? String) = m match
  case s: String => 1                   // warn unreachable
  case _ => 2

// A type test against `T ? E` that erases to the erasure of `T` is checked like
// a test against `T`, using the result type of a maybe scrutinee, or the type of
// any other scrutinee.
def fromPayload(x: Seq[Int]?) = x match
  case y: List[Int]? => 1
  case _ => 2

def fromUnrelatedPayload(x: Seq[Any]?) = x match
  case y: List[Int]? => 1                // warn typetest
  case _ => 2

def fromNonMaybe(x: Seq[Int]) = x match
  case y: List[Int]? => 1
  case _ => 2

def fromUnrelatedNonMaybe(x: Seq[Any]) = x match
  case y: List[Int]? => 1                // warn typetest
  case _ => 2

// A value of `T` that is neither nullable nor a maybe value represents an `Ok`
// of `T ? E`, so a type test against `T ? E` is exact and covers it.
def plainScrutinee(x: List[Int]) = x match
  case y: List[Int]? => 1
  case _ => 2                           // warn unreachable

def plainScrutineeExhaustive(x: List[Int]) = x match
  case y: List[Int]? => 1

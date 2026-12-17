//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// Type tests against maybe types. A typed pattern `y: T ? E` tests against the
// erasure of `T ? E`, and like every typed pattern it does not match `null`.

def generic[T](x: T): String = Ok(x) match
  case y: String? => s"string $y"
  case _ => "fallback"

def self(s: String?): String = s match
  case y: String? => s"matched $y"
  case _ => "fell through"

def direct(x: String?) = x.isInstanceOf[String]
def widened(x: String?) = (x: String | Null).isInstanceOf[String]

def payload(m: Option[String]?) = m match
  case x: Option[?] => 1
  case null => 2

def boxed(m: Int?) = m match
  case n: Int => n
  case null => 0

def plainScrutinee(x: List[Int]) = x match
  case y: List[Int]? => y match
    case Ok(l) => l.length
    case null => -1

@main def Test =
  println(generic("a"))
  println(generic(42))
  println(self("a"))
  println(self(null))
  println((direct("abc"), widened("abc")))
  println((direct(null), widened(null)))
  println(List(payload(Some("a")), payload(None), payload(null)))
  println(List(boxed(3), boxed(null)))
  println(List(plainScrutinee(List(1)), plainScrutinee(List(2))))

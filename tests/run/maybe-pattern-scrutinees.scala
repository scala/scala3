//> using options -Yexplicit-nulls

// `Ok(...)` and `Err(...)` patterns on scrutinees that conform to a maybe type
// without being one: `(T ? E) | Null`, `Null`, GADT-refined abstract types.
import language.experimental.errorHandling

// `(Int ? String) | Null <: Int ? (String | Null)`, so `null` is `Err(null)`, with `e: String | Null`
def a(x: (Int ? String) | Null) = x match { case Err(e) => s"Err($e)"; case Ok(n) => s"Ok($n)"; case _ => "other" }
def a2(x: (Int ? (String | Null)) | Null) = x match { case Err(e) => s"Err($e)"; case Ok(n) => s"Ok($n)" }
def b(x: Null) = x match { case Err(_) => 1; case _ => 0 }
def b2(x: Null) = x match { case Ok(_) => 1; case _ => 0 }
enum Box[A] { case MB extends Box[Int ? String] }
def d[A](b: Box[A], x: A) = b match
  case Box.MB => x match { case Err(s) => s"Err(${s.length})"; case Ok(n) => s"Ok(${n + 1})" }
def p(x: (String | Null)?) = x match { case Ok(s) => s"Ok($s)"; case Err(_) => "Err" }

@main def Test =
  println(List(a(Ok(1)), a(Err("x")), a(null)))
  println(List(a2(Ok(1)), a2(Err("x")), a2(null)))
  println(List(b(null), b2(null)))
  println(List(d(Box.MB, Ok(1)), d(Box.MB, Err("abc"))))
  println(List(p(Ok(null)), p(Ok("s")), p(null)))

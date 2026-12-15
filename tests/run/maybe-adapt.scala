//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// T to T ? E: a widening cast, for any E
def h(x: Int): Int ? String = x
def testPos(x: Int): Int ? String = if x >= 0 then x else Err(s"negative $x")

// T | Null to T?: null is the empty value
def f(x: String | Null): String? = x

// T | Null to T ? E where E admits Null: null is Err(null)
def k(x: String | Null): String ? Any = x

@main def Test =
  val s: String? = "a"   // ok
  val x: String | Null = null
  val y: String? = x
  assert(y == null)

  assert((h(1): Any) == 1)
  h(2) match
    case Ok(n) => assert(n == 2)
    case Err(_) => assert(false)
  testPos(-1) match
    case Ok(_) => assert(false)
    case Err(e) => assert(e == "negative -1")

  assert(f("a") == "a")
  assert(f(null) == null)
  f(null) match
    case Ok(_) => assert(false)
    case null => ()
  f("b") match
    case Ok(str) => assert(str == "b")
    case null => assert(false)

  k(null) match
    case Ok(_) => assert(false)
    case Err(e) => assert(e == null)
  k("c") match
    case Ok(str) => assert(str == "c")
    case Err(_) => assert(false)

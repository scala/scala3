//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// `Singleton` does not exclude `null`, so `Err(s)` must not be
// specialized to `new Fail(s)`, which would break `Err(null) == null`.
@main def Test =
  val n: String? = null
  val s: (String?) & Singleton = n
  val err: Int ? Any = Err(s)
  val res = err match
    case null => "null"
    case Err(v) => s"Err($v)"
    case Ok(_) => "Ok"
  assert(res == "null", res)

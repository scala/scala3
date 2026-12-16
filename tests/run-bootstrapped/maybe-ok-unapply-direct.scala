//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// `Ok.unapply` called directly extracts the result of an `Ok` value, and
// fails (returns an empty maybe) on `Err` values.
@main def Test =
  val ok: Int ? String = Ok(1)
  val err: Int ? String = Err("boom")
  assert(Ok.unapply(err) == null)
  Ok.unapply(ok) match
    case Ok(n) => assert(n == 1)
    case _ => assert(false)
  val present: (String | Null)? = Ok(null)
  Ok.unapply(present) match
    case Ok(s) => assert(s == null)
    case _ => assert(false)

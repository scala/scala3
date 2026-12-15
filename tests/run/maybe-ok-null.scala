//> using options -Yexplicit-nulls -Werror
import language.experimental.errorHandling

// `Ok(null)` must not warn (the inlined body of `Ok.apply` contains a type
// test that can never succeed on `Null`), and must be a present `null`.
@main def Test =
  val present: (String | Null)? = Ok(null)
  val res = present match
    case Ok(x) => s"Ok($x)"
    case null => "absent"
  assert(res == "Ok(null)", res)
  var count = 0
  def sideEffect(): Null = { count += 1; null }
  val p2: (String | Null)? = Ok(sideEffect())
  assert(count == 1)
  assert(p2 != null)

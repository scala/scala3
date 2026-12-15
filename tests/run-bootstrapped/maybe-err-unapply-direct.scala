//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// `Err.unapply` called directly must fail (return an empty maybe) on `Ok`
// values instead of throwing a `MatchError`.
@main def Test =
  val ok: Int ? String = Ok(1)
  val err: Int ? String = Err("boom")
  assert(Err.unapply(ok) == null)
  Err.unapply(err) match
    case Ok(e) => assert(e == "boom")
    case _ => assert(false)

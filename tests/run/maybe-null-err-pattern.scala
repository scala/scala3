//> using options -Yexplicit-nulls
import language.experimental.errorHandling

// With a mixed error type, `case Ok(_)` and `case null` are not complementary:
// a non-null `Err` must still reach the `Err` case, whatever the case order.

def okFirst(x: Int ? (String | Null)): String = x match
  case Ok(v)  => s"ok $v"
  case null   => "err-null"
  case Err(e) => s"err $e"

def nullFirst(x: Int ? (String | Null)): String = x match
  case null   => "err-null"
  case Ok(v)  => s"ok $v"
  case Err(e) => s"err $e"

@main def Test =
  assert(okFirst(Err("boom")) == "err boom")
  assert(nullFirst(Err("boom")) == "err boom")
  assert(okFirst(Ok(1)) == "ok 1")
  assert(nullFirst(Ok(1)) == "ok 1")
  assert(okFirst(Err(null)) == "err-null")
  assert(nullFirst(Err(null)) == "err-null")

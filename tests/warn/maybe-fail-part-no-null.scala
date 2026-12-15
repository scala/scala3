//> using options -Yexplicit-nulls -Werror
import language.experimental.errorHandling

// The `null` value of `Int ? (String | Null)` is covered by `case null`,
// so there must be no "would fail on Err(_: Null)" warning.
def f(x: Int ? (String | Null)): Int = x match
  case Ok(v) => v
  case null => 0
  case Err(s: String) => s.length

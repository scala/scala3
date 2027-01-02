//> using options -source 3.11

// `_` can no longer be used as a wildcard type in 3.11, and is not yet a type lambda placeholder
def f(xs: List[_]): Int = xs.length // error
val c = classOf[Map[_, _ <: AnyRef]] // error // error

// in patterns, `_` is still allowed
def g(x: Any) = x match
  case _: List[_] => 1
  case _ => 2

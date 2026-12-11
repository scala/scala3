import compiletime.summonFrom

// Parentheses around summonFrom patterns are allowed
inline def f[T]: String = summonFrom {
  case (ord: Ordering[T]) => "ordered"
  case (_: Numeric[T]) => "numeric"
  case _ => "none"
}

def test = (f[Int], f[Object])

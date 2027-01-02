//> using options -Werror

def test = wrap[Tuple1[String]] match
  case (1, "a") => 1
  case _        => 2

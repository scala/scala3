// `Tuple(...)` patterns reduce in an inline match, like tuple patterns

transparent inline def second(inline t: (Int, String)): Any = inline t match
  case Tuple(a, b) => b
val s: String = second((1, "a"))

transparent inline def first(inline t: Tuple1[Int]): Any = inline t match
  case Tuple(a) => a
val i: Int = first(Tuple1(1))

transparent inline def empty(inline t: EmptyTuple): Any = inline t match
  case Tuple() => "empty"
val e: String = empty(EmptyTuple)

transparent inline def select(inline t: (Boolean, Int)): Any = inline t match
  case Tuple(true, b) => "yes"
  case Tuple(false, b) => b
val yes: String = select((true, 1))
val no: Int = select((false, 1))

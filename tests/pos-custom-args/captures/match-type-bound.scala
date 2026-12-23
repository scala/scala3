import language.experimental.captureChecking
object Test:
  type CListRefl[T <: Tuple] = T match
    case EmptyTuple => Nothing
    case h *: tl => Either[h, CListRefl[tl]]
  type Repr[M, Elems] = M match
    case Int => CListRefl[Elems]
    case String => Elems

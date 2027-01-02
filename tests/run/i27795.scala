type Wrap[T] <: Tuple = T match
  case String => Tuple1[String]

trait Wrapper[T] { type Out }
type Aux[T, O] = Wrapper[T] { type Out = O }

given [T]: Aux[T, Wrap[T]] = new Wrapper[T] { type Out = Wrap[T] }

def wrap(using w: Wrapper[String])(x: Tuple1[String]): w.Out = x.asInstanceOf[w.Out]

def isA(x: Tuple1[String]): Boolean =
  try
    wrap(x) match
      case Tuple1("a") => true
  catch case _: MatchError => false

@main def Test(): Unit =
  assert(isA(Tuple1("a")))
  assert(!isA(Tuple1("b")))

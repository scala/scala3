trait Wrapper[T] { type Out }
type Aux[T, O] = Wrapper[T] { type Out = O }

def wrap(using w: Wrapper[String]): w.Out = ???

object Tuples:
  type Wrap[T] <: Tuple = T match
    case String => Tuple1[String]
  given [T]: Aux[T, Wrap[T]] = ???

  def test = wrap match
    case Tuple1("a") => 1
    case _           => 2

  def nested = (wrap, wrap) match
    case (Tuple1("a"), Tuple1("b")) => 1
    case _                          => 2

  def partial = wrap match // warn
    case Tuple1("a") => 1

object Member:
  trait Foo[T]:
    type M <: Tuple = T match
      case String => Tuple1[String]

  def test(foo: Foo[String])(x: foo.M) = x match
    case Tuple1("a") => 1
    case _           => 2

object Booleans:
  type Wrap[T] <: Any = T match
    case String => Boolean
  given [T]: Aux[T, Wrap[T]] = ???

  def partial = wrap match // warn
    case true => 1

  def dead = wrap match
    case true  => 1
    case false => 2
    case _     => 3 // warn

object Main extends App:
  enum Extends[A, B]:
    case Ev[B, A <: B]() extends (Extends[A, B])

    def cast(a: A): B = this match {
      case Extends.Ev() => a
    }

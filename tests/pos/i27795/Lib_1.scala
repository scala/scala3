trait Wrapper[T] { type Out }
type Aux[T, O] = Wrapper[T] { type Out = O }

given [T <: Tuple]: Aux[T, Tuple.Concat[Tuple1[Int], T]] = ???

def wrap[T](using w: Wrapper[T]): w.Out = ???

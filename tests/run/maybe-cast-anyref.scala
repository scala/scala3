//> using options -Yexplicit-nulls
import language.experimental.errorHandling

def generic[A](x: A): A ? Int = Ok(x)
def specialized(x: AnyRef): AnyRef ? Int = Ok(x)

@main def Test() =
  (Err("inner"): Any) match
    case r: AnyRef =>
      println(generic(r).toEither)      // Right(Fail(inner))
      println(specialized(r).toEither)  // Left(inner)   <- success turned into failure
    case _ => ()


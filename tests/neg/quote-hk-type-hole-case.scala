import scala.quoted.*

// A capitalized name in an argument is a reference to an existing type, not a pattern type variable
def capitalizedArgument(using Quotes): Unit =
  Type.of[Option[Int]] match
    case '[type f[_]; f[X]] => () // error
    case _ => ()

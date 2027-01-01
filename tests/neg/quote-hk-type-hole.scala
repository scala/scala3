import scala.quoted.*

def undeclared(using Quotes): Unit =
  Type.of[Option[Int]] match
    case '[f[x]] => () // error: an undeclared hole has no kind
    case _ => ()

def wrongArity(using Quotes): Unit =
  Type.of[Option[Int]] match
    case '[type f[_]; f[x, y]] => () // error
    case _ => ()

def alias(using Quotes): Unit =
  Type.of[Option[Int]] match
    case '[type f[X] = List[X]; f[x]] => () // error
    case _ => ()

def properScrutineeHigherKindedPattern(using Quotes): Unit =
  Type.of[Option[Int]] match
    case '[type f[_]; f] => () // error
    case _ => ()

def higherKindedScrutineeProperPattern(using Quotes): Unit =
  Type.of[Option] match
    case '[type f[_]; f] => ()
    case '[x] => () // error
    case _ => ()

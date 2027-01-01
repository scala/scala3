import scala.quoted.*

inline def upper[T]: String = ${ upperImpl[T] }
inline def lower[T]: String = ${ lowerImpl[T] }
inline def both[T]: String = ${ bothImpl[T] }
inline def depBound[T]: String = ${ depBoundImpl[T] }

// upper bound on the constructor: only Iterable-like constructors match
def upperImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[X] <: Iterable[X]; f[x]] => s"Iterable-like x=${Type.show[x]}"
    case _ => "no match")

// bound on the argument hole
def lowerImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; type x <: Number; f[x]] => s"f[x <: Number] x=${Type.show[x]}"
    case _ => "no match")

def bothImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[X] <: Iterable[X]; type x <: AnyVal; f[x]] => s"ok x=${Type.show[x]}"
    case _ => "no match")

// the bound of the constructor mentions its own parameter
def depBoundImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[X] <: Seq[X]; f[x]] => s"Seq-like x=${Type.show[x]}"
    case _ => "no match")

inline def selfBound[T]: String = ${ selfBoundImpl[T] }
inline def paramBound[T]: String = ${ paramBoundImpl[T] }
inline def paramBoundArg[T]: String = ${ paramBoundArgImpl[T] }
inline def paramLower[T]: String = ${ paramLowerImpl[T] }

// the bound of the hole mentions its own parameter
def selfBoundImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[X] <: Option[X]; f[x]] => s"Option-like x=${Type.show[x]}"
    case _ => "no match")

// bound on the parameter of the hole, not on the hole itself
def paramBoundImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_ <: Int]; f[x]] => s"f[_ <: Int] x=${Type.show[x]}"
    case _ => "no match")

def paramBoundArgImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_ <: Int]; f[Int]] => "f[Int]"
    case _ => "no match")

def paramLowerImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_ >: Int]; f[x]] => s"f[_ >: Int] x=${Type.show[x]}"
    case _ => "no match")

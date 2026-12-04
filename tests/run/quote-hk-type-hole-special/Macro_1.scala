import scala.quoted.*

inline def unary[T]: String = ${ unaryImpl[T] }
inline def repeatedBinary[T]: String = ${ repeatedBinaryImpl[T] }
inline def repeatedUnary[T]: String = ${ repeatedUnaryImpl[T] }
inline def build[T]: Any = ${ buildImpl[T] }
inline def pass[T](inline x: T): Any = ${ passImpl('x) }

def unaryImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x]] => s"x=${Type.show[x]}"
    case _ => "no match")

// the same type variable used for both arguments
def repeatedBinaryImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_, _]; f[x, x]] => s"f[x, x] x=${Type.show[x]}"
    case _ => "no match")

def repeatedUnaryImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; (f[x], f[x])] => s"(f[x], f[x]) x=${Type.show[x]}"
    case _ => "no match")

// the type variable is used in the generated code, which is then run
def buildImpl[T: Type](using Quotes): Expr[Any] =
  Type.of[T] match
    case '[type f[_]; f[x]] => '{ (List.empty[f[x]], List.empty[x]).productArity }
    case _ => '{ -1 }

def passImpl[T: Type](e: Expr[T])(using Quotes): Expr[Any] =
  e match
    case '{ type f[_]; $y: f[a] } => '{ ($y, 0)._2 }
    case _ => '{ -1 }

inline def unarySpecial[T]: String = ${ unaryImplSpecial[T] }
inline def binary[T]: String = ${ binaryImpl[T] }
inline def tupleLike[T]: String = ${ tupleLikeImpl[T] }

def unaryImplSpecial[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x]] => s"unary x=${Type.show[x]}"
    case _ => "no match")

def binaryImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_, _]; f[x, y]] => s"binary x=${Type.show[x]} y=${Type.show[y]}"
    case _ => "no match")

// the parameters of the type variable have the same bounds as the ones of `*:`
def tupleLikeImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[A, B <: Tuple]; f[x, y]] => s"tupleLike x=${Type.show[x]} y=${Type.show[y]}"
    case _ => "no match")

inline def unaryMisc[T]: String = ${ unaryImplMisc[T] }
inline def deep[T]: String = ${ deepImpl[T] }
inline def refinedPattern[T]: String = ${ refinedPatternImpl[T] }
inline def intersectionPattern[T]: String = ${ intersectionPatternImpl[T] }
inline def arity4[T]: String = ${ arity4Impl[T] }
inline def lambdaPattern[K[_]]: String = ${ lambdaPatternImpl[K] }
inline def shadow[F[_]]: String = ${ shadowImpl[F] }
inline def context[T]: String = ${ contextImpl[T] }

def unaryImplMisc[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x]] => s"unary x=${Type.show[x]}"
    case _ => "no match")

def deepImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; type g[_]; type h[_]; f[g[h[x]]]] => s"f[g[h[x]]] x=${Type.show[x]}"
    case _ => "no match")

def refinedPatternImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x] { def size: Int }] => s"refined x=${Type.show[x]}"
    case _ => "no match")

def intersectionPatternImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x] & Serializable] => s"f[x] & Serializable x=${Type.show[x]}"
    case _ => "no match")

def arity4Impl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_, _, _, _]; f[a, b, c, d]] => s"arity 4 ${Type.show[a]} ${Type.show[d]}"
    case _ => "no match")

def lambdaPatternImpl[K[_]: Type](using Quotes): Expr[String] =
  Expr(Type.of[K] match
    case '[type f[_]; [A] =>> f[A]] => s"eta f[Int]=${Type.show[f[Int]]}"
    case _ => "no match")

// a pattern type variable that has the name of a type parameter in scope
def shadowImpl[f[_]: Type](using Quotes): Expr[String] =
  Expr(Type.of[f[Int]] match
    case '[type f[_]; f[x]] => s"shadow x=${Type.show[x]}"
    case _ => "no match")

def contextImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; Int ?=> f[x]] => s"context x=${Type.show[x]}"
    case _ => "no match")

inline def unaryEither[T]: String = ${ unaryImplEither[T] }
inline def plain[T]: String = ${ plainImpl[T] }
inline def unionPattern[T]: String = ${ unionPatternImpl[T] }
inline def plainUnionPattern[T]: String = ${ plainUnionPatternImpl[T] }

def unaryImplEither[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x]] => s"f[x] x=${Type.show[x]}"
    case _ => "no match")

def plainImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[List[x]] => s"List[x] x=${Type.show[x]}"
    case _ => "no match")

def unionPatternImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; type g[_]; f[x] | g[y]] => s"f[x] | g[y] x=${Type.show[x]} y=${Type.show[y]}"
    case _ => "no match")

def plainUnionPatternImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[Option[x] | List[y]] => s"Option[x] | List[y] x=${Type.show[x]} y=${Type.show[y]}"
    case _ => "no match")

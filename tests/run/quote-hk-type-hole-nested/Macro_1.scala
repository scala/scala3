import scala.quoted.*

inline def two[T]: String = ${ twoImpl[T] }
inline def binary[T]: String = ${ binaryImpl[T] }
inline def partial[T]: String = ${ partialImpl[T] }
inline def mixed[T]: String = ${ mixedImpl[T] }
inline def order[T]: String = ${ orderImpl[T] }

def twoImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; type g[_]; (f[x], g[y])] => s"(f[x], g[y]) x=${Type.show[x]} y=${Type.show[y]} f[Int]=${Type.show[f[Int]]} g[Int]=${Type.show[g[Int]]}"
    case _ => "no match")

def binaryImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_, _]; f[x, y]] => s"f[x, y] x=${Type.show[x]} y=${Type.show[y]} f[Int, Int]=${Type.show[f[Int, Int]]}"
    case _ => "no match")

// matching a constructor of different arity than the scrutinee
def partialImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x]] => s"unary x=${Type.show[x]}"
    case '[type f[_, _]; f[x, y]] => s"binary x=${Type.show[x]} y=${Type.show[y]}"
    case '[type f[_, _, _]; f[x, y, z]] => s"ternary"
    case _ => "no match")

// a * hole and a higher-kinded hole in the same pattern
def mixedImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; (a, f[a])] => s"(a, f[a]) a=${Type.show[a]}"
    case _ => "no match")

// order of the cases must not matter for the result
def orderImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[String]] => "first: f[String]"
    case '[type f[_]; f[x]] => s"second: f[x] x=${Type.show[x]}"
    case _ => "no match")

trait Sink[-A]

inline def inList[T]: String = ${ inListImpl[T] }
inline def inEither[T]: String = ${ inEitherImpl[T] }
inline def inFun[T]: String = ${ inFunImpl[T] }
inline def inTuple[T]: String = ${ inTupleImpl[T] }
inline def twice[T]: String = ${ twiceImpl[T] }
inline def argIsApplied[T]: String = ${ argIsAppliedImpl[T] }
inline def deep[T]: String = ${ deepImpl[T] }
inline def contra[T]: String = ${ contraImpl[T] }
inline def covariantContext[T]: String = ${ covariantContextImpl[T] }

def inListImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; List[f[x]]] => s"List[f[x]] x=${Type.show[x]} f[Char]=${Type.show[f[Char]]}"
    case _ => "no match")

def inEitherImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; Either[f[x], y]] => s"Either[f[x], y] x=${Type.show[x]} y=${Type.show[y]}"
    case _ => "no match")

def inFunImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x] => f[y]] => s"f[x] => f[y] x=${Type.show[x]} y=${Type.show[y]}"
    case _ => "no match")

def inTupleImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; (f[Int], f[x])] => s"(f[Int], f[x]) x=${Type.show[x]}"
    case _ => "no match")

// the same hole used twice at different arguments must be consistent
def twiceImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; Either[f[Int], f[String]]] => "Either[f[Int], f[String]]"
    case _ => "no match")

def argIsAppliedImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; type g[_]; f[g[x]]] => s"f[g[x]] x=${Type.show[x]}"
    case _ => "no match")

def deepImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; Option[List[f[x]]]] => s"Option[List[f[x]]] x=${Type.show[x]}"
    case _ => "no match")

// The parameters of a higher-kinded hole in a contravariant position are approximated from above
def contraImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x] => Any] => s"f[x] => Any x=${Type.show[x]}"
    case '[type f[_]; (f[x] => Any) => Any] => s"(f[x] => Any) => Any x=${Type.show[x]}"
    case _ => "no match")

// the bound is chosen by the variance of the bound constructor, not only by the position of the variable
def covariantContextImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x]] => s"f[x] x=${Type.show[x]}"
    case _ => "no match")

trait Wrap[F[_]]
class Compose[F[_], A]
class Outer { class In[A] }
type M[A] = Map[String, A]

inline def variance[T]: String = ${ varianceImpl[T] }
inline def higherOrder[T]: String = ${ higherOrderImpl[T] }
inline def abstractTycon[F[_]]: String = ${ abstractTyconImpl[F] }
inline def abstractTwice[F[_], G[_]]: String = ${ abstractTwiceImpl[F, G] }
inline def special[T]: String = ${ specialImpl[T] }
inline def unused[T]: String = ${ unusedImpl[T] }
inline def tyconShape[T]: String = ${ tyconShapeImpl[T] }

// the declared variance of the hole must be compatible with the matched constructor
def varianceImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[+X]; f[x]] => s"covariant hole x=${Type.show[x]}"
    case '[type f[-X]; f[x]] => s"contravariant hole x=${Type.show[x]}"
    case '[type f[X]; f[x]] => s"invariant hole x=${Type.show[x]}"
    case _ => "no match")

def higherOrderImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type h[k[_]]; type g[_]; h[g]] => s"h[g] g[Int]=${Type.show[g[Int]]}"
    case '[type h[k[_], a]; h[Option, x]] => s"h[Option, x] x=${Type.show[x]}"
    case '[type h[k[_], a]; type g[_]; h[g, x]] => s"h[g, x] g[Boolean]=${Type.show[g[Boolean]]} x=${Type.show[x]}"
    case _ => "no match")

def abstractTyconImpl[F[_]: Type](using Quotes): Expr[String] =
  Expr(Type.of[F[Int]] match
    case '[type f[_]; f[x]] => s"f[Boolean]=${Type.show[f[Boolean]]} x=${Type.show[x]}"
    case _ => "no match")

// the same abstract constructor used twice, and two different abstract constructors
def abstractTwiceImpl[F[_]: Type, G[_]: Type](using Quotes): Expr[String] =
  def check(tpe: Type[?]): String = tpe match
    case '[type f[_]; (f[Int], f[x])] => s"x=${Type.show[x]}"
    case _ => "no match"
  Expr(s"same: ${check(Type.of[(F[Int], F[String])])}; different: ${check(Type.of[(F[Int], G[String])])}")

def specialImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x]] => s"f[x] x=${Type.show[x]}"
    case _ => "no match")

// the hole is declared but never constrained by the scrutinee
def unusedImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; Int] => "Int"
    case _ => "no match")

def tyconShapeImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x]] => s"unary x=${Type.show[x]}"
    case '[type g[_, _]; g[x, y]] => s"binary x=${Type.show[x]} y=${Type.show[y]}"
    case _ => "no match")

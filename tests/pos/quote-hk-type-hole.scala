import scala.quoted.*

// Higher-kinded type holes in quote patterns type check in all these positions
def types(using Quotes): Unit =
  Type.of[Option[Int]] match
    case '[type f[_]; f[x]] => Type.of[f[x]]; Type.of[f[Boolean]]
  Type.of[Map[Int, String]] match
    case '[type f[_, _]; f[x, y]] => Type.of[f[y, x]]
  Type.of[Option[Int]] match
    case '[type f[X] <: Iterable[X]; f[x]] => ()
  Type.of[Option[Int]] match
    case '[type f[_]; type x <: Int; f[x]] => Type.of[f[x]]
  Type.of[(Option[Int], List[Int])] match
    case '[type f[_]; type g[_]; (f[x], g[y])] => Type.of[(g[x], f[y])]
  Type.of[List[Option[Int]]] match
    case '[type f[_]; List[f[x]]] => Type.of[List[f[x]]]
  Type.of[Option[List[Int]]] match
    case '[type f[_]; type g[_]; f[g[x]]] => Type.of[f[g[x]]]
  Type.of[Int => Option[Int]] match
    case '[type f[_]; x => f[y]] => Type.of[x => f[y]]

def exprs(e: Expr[Any])(using Quotes): Unit =
  e match
    case '{ type f[_]; $x: f[a] } => Type.of[f[a]]
  e match
    case '{ type f[_, _]; $x: f[a, b] } => Type.of[f[b, a]]
  e match
    case '{ type f[_]; ($x: f[a], 1) } => Type.of[f[a]]

// A higher-kinded hole next to type arguments of a regular type
def mixed(using Quotes): Unit =
  Type.of[(Int, List[Int])] match
    case '[type f[_]; (a, f[a])] => Type.of[f[a]]

// Same code as in the reference documentation
def argument[T: Type](using Quotes): Type[?] =
  Type.of[T] match
    case '[type f[_]; f[x]] => Type.of[x]
    case '[type f[_, _]; f[x, y]] => Type.of[(x, y)]
    case '[type f[X] <: Iterable[X]; f[x]] => Type.of[x]

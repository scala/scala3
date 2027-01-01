import scala.quoted.*

trait Foo:
  type Bar
  type Baz[A]

inline def hkArg[T]: String = ${ hkArgImpl[T] }
inline def hkApplied[T]: String = ${ hkAppliedImpl[T] }
inline def hkExact[T]: String = ${ hkExactImpl[T] }
inline def hkMember(foo: Foo): String = ${ hkMemberImpl('foo) }

// The hole `x` is an argument of the higher-kinded hole `f`
def hkArgImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x]] => s"f[x] x=${Type.show[x]}"
    case _ => "no match")

// The higher-kinded hole `f` is re-applied to a different argument
def hkAppliedImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[x]] => s"f[Boolean]=${Type.show[f[Boolean]]}"
    case _ => "no match")

def hkExactImpl[T: Type](using Quotes): Expr[String] =
  Expr(Type.of[T] match
    case '[type f[_]; f[Int]] => "f[Int]"
    case '[type f[_, _]; f[Int, x]] => s"f[Int, x] x=${Type.show[x]}"
    case _ => "no match")

def hkMemberImpl(foo: Expr[Foo])(using Quotes): Expr[String] =
  Expr(foo match
    case '{ type baz[_]; $ignored: Foo { type Baz[A] = baz[A] } } => s"Baz[Int]=${Type.show[baz[Int]]}"
    case _ => "no match")

def idf[A](a: A): A = a


inline def exprHole[T](inline x: T): String = ${ exprHoleImpl('x) }
inline def exprApply[T](inline x: T): String = ${ exprApplyImpl('x) }
inline def exprAscribed[T](inline x: T): String = ${ exprAscribedImpl('x) }

def exprHoleImpl[T: Type](e: Expr[T])(using Quotes): Expr[String] =
  Expr(e match
    case '{ type f[_]; $x: f[a] } => s"f[a] a=${Type.show[a]}"
    case _ => "no match")

def exprApplyImpl[T: Type](e: Expr[T])(using Quotes): Expr[String] =
  Expr(e match
    case '{ type f[_]; idf[f[a]]($x) } => s"idf[f[a]] a=${Type.show[a]}"
    case _ => "no match")

def exprAscribedImpl[T: Type](e: Expr[T])(using Quotes): Expr[String] =
  Expr(e match
    case '{ type f[_]; ($x: f[a], 1) } => s"(f[a], 1) a=${Type.show[a]}"
    case _ => "no match")

// The scrutinee kind is unknown, so a pattern of any kind is accepted
inline def kindOf[K <: AnyKind]: String = ${ kindOfImpl[K] }

def kindOfImpl[K <: AnyKind : Type](using Quotes): Expr[String] =
  Expr(Type.of[K] match
    case '[type f[X, Y]; f] => "binary"
    case '[type f[X]; f] => "unary"
    case '[type k <: AnyKind; k] => "other")

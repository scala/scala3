
import scala.quoted.*

@deprecated object A

object lib:
  inline def m() = ${mImpl}

  def mImpl(using Quotes): Expr[Any] =
    import quotes.reflect.*
    Ref(Symbol.classSymbol("A$").companionModule).asExpr

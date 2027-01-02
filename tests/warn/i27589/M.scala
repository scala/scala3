import scala.quoted.*

object M:
  transparent inline def run[T](inline useTreeMap: Boolean)(inline body: T): T = ${ impl('useTreeMap, 'body) }

  def impl[T: Type](useTreeMap: Expr[Boolean], body: Expr[T])(using Quotes): Expr[T] =
    import quotes.reflect.*
    if useTreeMap.valueOrAbort then new TreeMap {}.transformTerm(body.asTerm)(Symbol.spliceOwner).asExprOf[T]
    else body

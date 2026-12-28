import scala.quoted.*

inline def showImports(inline x: Any): String = ${ showImportsImpl('x) }

def showImportsImpl(x: Expr[Any])(using Quotes): Expr[String] =
  import quotes.reflect.*
  val acc = new TreeAccumulator[List[String]]:
    def foldTree(imports: List[String], tree: Tree)(owner: Symbol): List[String] = tree match
      case tree: Import => tree.show :: imports
      case _ => foldOverTree(imports, tree)(owner)
  Expr(acc.foldTree(Nil, x.asTerm)(Symbol.spliceOwner).reverse.mkString("\n"))

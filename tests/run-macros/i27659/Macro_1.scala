import scala.quoted.*

class ann(f: Int => Int) extends scala.annotation.StaticAnnotation

@ann(_ + 1) class Foo

object M:
  inline def twice[T]: Int = ${ impl[T] }
  def impl[T: Type](using Quotes): Expr[Int] =
    import quotes.reflect.*
    val f = TypeRepr.of[T].typeSymbol.annotations
      .filter(_.tpe <:< TypeRepr.of[ann])
      .collectFirst { case Apply(_, List(arg)) => arg.asExprOf[Int => Int] }
      .get
    '{ $f(1) + $f(2) }

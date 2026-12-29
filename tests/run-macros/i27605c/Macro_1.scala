// scalajs: --skip

import java.lang.invoke.*
import scala.quoted.*

object Macro:
  inline def call[A](h: MethodHandle, a: A): A = ${ callImpl[A]('h, 'a) }
  def callImpl[A: Type](h: Expr[MethodHandle], a: Expr[A])(using Quotes): Expr[A] =
    '{ $h.invokeExact($a): A }

  // `U` is defined in the outer quote and captured by the nested one
  inline def captured(h: MethodHandle): Any = ${ capturedImpl('h) }
  def capturedImpl(h: Expr[MethodHandle])(using Quotes): Expr[Any] =
    '{ def g[U](u: U): Any = ${ val e = '{ $h.invoke(u): Any }; e }; g[String]("captured") }

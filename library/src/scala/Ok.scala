package scala

import scala.runtime.{MaybeCase, Valid}
import scala.compiletime.Maybe
import annotation.experimental

@experimental
object Ok:
  inline def apply[T](x: T): Maybe[T, Nothing] = {
    if x == null || x.isInstanceOf[MaybeCase] then new Valid(x)
    else x
  }.asInstanceOf[Maybe[T, Nothing]]

  // Patterns `Ok(...)` are compiled by the pattern matcher to specialized code that
  // does not call this method. It is still needed for typing, and for direct calls.
  def unapply[T](x: Maybe[T, Any]): Maybe[T, Null] = x.runtimeChecked match
    case Ok(y) => Ok(y)
    case _ => null.asInstanceOf[Maybe[T, Null]]

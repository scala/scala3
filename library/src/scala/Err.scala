package scala

import compiletime.Maybe
import annotation.experimental

@experimental
object Err:

  // `inline` needed since nonbootstrapped 3.9.0 compiler
  //  uses a different erasure for Maybe than bootstrapped
  //  3.10.0 compiler. `inline` is also beneficial since it can
  //  remove the condition and the `if` when the argument is known.
  inline def apply[E](e: E): Maybe[Nothing, E] =
    (if e == null then null else new runtime.Fail(e))
      .asInstanceOf[Maybe[Nothing, E]]

  // Note: `Err(...)` patterns are compiled by the pattern matcher to specialized code that
  // does not call this method.
  def unapply[E](x: Maybe[Any, E]): Maybe[E, Null] = x.runtimeChecked match
    case Err(e) => Ok(e)
    case _ => null.asInstanceOf[Maybe[E, Null]]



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

  /** Will be replaced by compiler with specialized code */
  def unapply[E](x: Maybe[Any, E]): Maybe[E, Nothing] = x.runtimeChecked match
    case Err(e) => Ok(e)



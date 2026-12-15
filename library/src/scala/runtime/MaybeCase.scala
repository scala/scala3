package scala.runtime

import annotation.experimental

@experimental
/** A common superclass for `Valid` and `Fail` */
sealed abstract class MaybeCase

@experimental
/** An internal runtime class used by the `Ok` constructor */
sealed class Valid(val elem: Any) extends MaybeCase:
  override def equals(that: Any): Boolean = that match
    case that: Valid => elem == that.elem
    case _ => false
  override def hashCode: Int = elem.## + 1
  override def toString = s"Valid($elem)"

@experimental
/** An internal runtime class used by the `Err` constructor */
sealed class Fail[+E](val elem: E) extends MaybeCase:
  override def equals(that: Any): Boolean = that match
    case that: Fail[?] => elem == that.elem
    case _ => false
  override def hashCode: Int = elem.## + 2
  override def toString = s"Fail($elem)"

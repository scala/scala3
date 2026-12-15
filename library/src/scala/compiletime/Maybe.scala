package scala.compiletime

import scala.runtime.Valid
import annotation.experimental
import scala.util.boundary.break

/** Under experimental.errorHandling, a trait backing maybe types `T?` */
@experimental
sealed trait Maybe[+T, +E] extends Any, Matchable {
  def isEmpty: Boolean

  /** The `get` method needs to exist for pattern matching, but it is
   *  not accessible to user programs.
   */
  private[compiletime] def get: T
}

@experimental
object Maybe {

  /** A value of type `T` can be compared with a value of a maybe type `U ? E`
   *  if `T` can be compared with `U`. This is needed since `T` is not a subtype
   *  of `T ? E`; values of `T` are instead adapted to `T ? E` when needed.
   */
  given canEqualMaybeRight[T, U, E](using eq: CanEqual[T, U]): CanEqual[T, Maybe[U, Null]] = CanEqual.derived

  /** A value of a maybe type `T ? E` can be compared with a value of type `U`
   *  if `T` can be compared with `U`.
   */
  given canEqualMaybeLeft[T, U, E](using eq: CanEqual[T, U]): CanEqual[Maybe[T, Null], U] = CanEqual.derived

  given canEqualMaybe[T1, T2, E1, E2](using eqT: CanEqual[T1, T2], eqE: CanEqual[E1, E2]): CanEqual[Maybe[T1, E1], Maybe[T2, E2]] = CanEqual.derived

  extension [A, E](x: Maybe[A, E])
    inline def ? (using maybe.CanErr[E]): A =
      x.runtimeChecked match  // runtime checked needed for non-bootstrapped compilation
      case Ok(y) => y
      case Err(e) => break(Err(e))

    def withErr[E1](e: E1): Maybe[A, E1] = x.runtimeChecked match
      case Ok(y) => Ok(y)
      case Err(_) => Err(e)

    def mapErr[E1](f: E => E1): Maybe[A, E1] = x.runtimeChecked match
      case Ok(y) => Ok(y)
      case Err(e) => Err(f(e))

    def map[B](f: A => B): Maybe[B, E] = x.runtimeChecked match
      case Ok(y) => Ok(f(y))
      case Err(e) => Err(e)

    def flatMap[B](f: A => Maybe[B, E]): Maybe[B, E] = x.runtimeChecked match
      case Ok(y) => f(y)
      case Err(e) => Err(e)

    def foreach[U](f: A => U): Unit = x.runtimeChecked match
      case Ok(y) => f(y)
      case Err(_) =>

    def toEither: Either[E, A] = x.runtimeChecked match
      case Ok(y) => Right(y)
      case Err(e) => Left(e)

  extension [A](x: Maybe[A, Null])
    def toOption: Option[A] = x.runtimeChecked match
      case Ok(y) => Some(y)
      case Err(e) => None

    def filter(p: A => Boolean): Maybe[A, Null] = x.runtimeChecked match
      case Ok(y) if p(y) => x
      case _ => null.asInstanceOf[Maybe[A, Null]]

    def filterNot(p: A => Boolean): Maybe[A, Null] = x.filter(!p(_))

    def withFilter(p: A => Boolean): WithFilter[A] = WithFilter(x, p)

  class WithFilter[A](x: Maybe[A, Null], p: A => Boolean):
    def map[B](f: A => B): Maybe[B, Null] = x.filter(p).map(f)
    def flatMap[B](f: A => Maybe[B, Null]): Maybe[B, Null] = x.filter(p).flatMap(f)
    def foreach[U](f: A => U): Unit = x.filter(p).foreach(f)
    def withFilter(q: A => Boolean): WithFilter[A] = new WithFilter(x, x => p(x) && q(x))
}



/*
 * Scala (https://www.scala-lang.org)
 *
 * Copyright EPFL and Lightbend, Inc. dba Akka
 *
 * Licensed under Apache License 2.0
 * (http://www.apache.org/licenses/LICENSE-2.0).
 *
 * See the NOTICE file distributed with this work for
 * additional information regarding copyright ownership.
 */

package scala.util.control

import scala.language.`2.13`
import annotation.{static, tailrec}

/** Methods exported by this object implement tail calls via trampolining.
 *
 *  Tail calling methods must either return their result using `done` or call the
 *  next method using `tailcall`. Both return an instance of `TailRec`. The result
 *  of evaluating a tailcalling function can be retrieved from a `TailRec`
 *  value using method `result`.
 *
 *  Implemented as described in "Stackless Scala with Free Monads"
 *  [[https://blog.higher-order.com/assets/trampolines.pdf]]
 *
 *  ```scala sc-hidden sc-name:tailcalls-import
 *  import scala.util.control.TailCalls._
 *  ```
 *
 *  Here's a usage example:
 *  ```scala sc:compile sc-compile-with:tailcalls-import
 *  def isEven(xs: List[Int]): TailRec[Boolean] =
 *    if (xs.isEmpty) done(true) else tailcall(isOdd(xs.tail))
 *
 *  def isOdd(xs: List[Int]): TailRec[Boolean] =
 *   if (xs.isEmpty) done(false) else tailcall(isEven(xs.tail))
 *
 *  isEven((1 to 100000).toList).result
 *
 *  def fib(n: Int): TailRec[Int] =
 *    if (n < 2) done(n) else for {
 *      x <- tailcall(fib(n - 1))
 *      y <- tailcall(fib(n - 2))
 *    } yield x + y
 *
 *  fib(40).result
 *  ```
 */
object TailCalls {

  /** This class represents a tailcalling computation.
   *
   *  @tparam A the result type of the computation
   */
  sealed abstract class TailRec[+A] {

    /** Continue the computation with `f`.
     *
     *  @tparam B the result type of the mapped computation
     *  @param f the function to apply to the result, transforming `A` to `B`
     *  @return a new tailcalling computation that produces `f` applied to the result of this computation
     */
    final def map[B](f: A => B): TailRec[B] = flatMap(a => Call(() => Done(f(a))))

    /** Continue the computation with `f` and merge the trampolining
     *  of this computation with that of `f`. 
     *
     *  @tparam B the result type of the continuation
     *  @param f the function to apply to the result, returning a new tailcalling computation
     *  @return a tailcalling computation that runs this computation and then continues with `f` applied to its result
     */
    final def flatMap[B](f: A => TailRec[B]): TailRec[B] = this match {
      case Done(a)         => Call(() => f(a))
      case Call(_)         => Cont(this, f)
      // Take advantage of the monad associative law to optimize the size of the required stack
      case c: Cont[a1, b1] => Cont(c.a, (x: a1) => c.f(x).flatMap(f))
    }

    /** Returns either the next step of the tailcalling computation,
     *  or the result if there are no more steps. 
     */
    @tailrec final def resume: Either[() => TailRec[A], A] = this match {
      case Done(a)    => Right(a)
      case Call(k)    => Left(k)
      case Cont(a, f) => a match {
        case Done(v)    => f(v).resume
        case Call(k)    => Left(() => k().flatMap(f))
        case Cont(b, g) => b.flatMap(x => g(x).flatMap(f)).resume
      }
    }

    /** Returns the result of the tailcalling computation. */
    @tailrec final def result: A = this match {
      case Done(a)    => a
      case Call(t)    => t().result
      case Cont(a, f) => a match {
        case Done(v)    => f(v).result
        case Call(t)    => t().flatMap(f).result
        case Cont(b, g) => b.flatMap(x => g(x).flatMap(f)).result
      }
    }
  }

  private[control] object TailRec {
    // The lambda bodies Scala 2 emitted for `map` and `flatMap`, called by Scala 2 code that inlined them,
    // kept for binary compatibility. Methods named like lambda bodies cannot have type parameters
    @static private[control] def `$anonfun$map$1`(f: Any => Any, a: Any): Call[Any] = Call(() => Done(f(a)))
    @static private[control] def `$anonfun$flatMap$1`(f: Any => TailRec[Any], a: Any): TailRec[Any] = f(a)
    @static private[control] def `$anonfun$flatMap$2`(c: Cont[Any, Any], f: Any => TailRec[Any], x: Any): TailRec[Any] =
      c.f(x).flatMap(f)
  }

  /** Internal class representing a tailcall.
   *
   *  @tparam A the result type of the computation
   *  @param rest a thunk that computes the next step of the tailcalling computation
   */
  protected case class Call[A](rest: () => TailRec[A]) extends TailRec[A]

  /** Internal class representing the final result returned from a tailcalling
   *  computation. 
   *
   *  @tparam A the result type of the computation
   *  @param value the final result of the tailcalling computation
   */
  protected case class Done[A](value: A) extends TailRec[A]

  /** Internal class representing a continuation with function A => TailRec[B].
   *  It is needed for the flatMap to be implemented. 
   *
   *  @tparam A the intermediate result type
   *  @tparam B the final result type of the continuation
   *  @param a the first computation to evaluate
   *  @param f the continuation function to apply to the result of `a`
   */
  protected case class Cont[A, B](a: TailRec[A], f: A => TailRec[B]) extends TailRec[B]

  /** Perform a tailcall.
   *
   *  @tparam A the result type of the tailcalling computation
   *  @param rest  the expression to be evaluated in the tailcall
   *  @return a `TailRec` object representing the expression `rest`
   */
  def tailcall[A](rest: => TailRec[A]): TailRec[A] = Call(() => rest)

  /** Returns the final result from a tailcalling computation.
   *
   *  @tparam A the result type of the computation
   *  @param result the value to wrap as a completed computation
   *  @return a `TailRec` object representing a computation which immediately
   *          returns `result`
   */
  def done[A](result: A): TailRec[A] = Done(result)

}

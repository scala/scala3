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

package scala

import scala.language.`2.13`
import scala.language.experimental.captureChecking

/** A function of 3 parameters.
 *
 *  @tparam T1 the type of the 1st argument
 *  @tparam T2 the type of the 2nd argument
 *  @tparam T3 the type of the 3rd argument
 *  @tparam R the return type of the function
 */
trait Function3[-T1, -T2, -T3, +R] extends AnyRef {
  /** Applies the body of this function to the arguments.
   *
   *  @param v1 the 1st argument
   *  @param v2 the 2nd argument
   *  @param v3 the 3rd argument
   *  @return   the result of function application.
   */
  def apply(v1: T1, v2: T2, v3: T3): R
  /** Creates a curried version of this function.
   *
   *  @return   a function `f` such that `f(x1)(x2)(x3) == apply(x1, x2, x3)`
   */
  @annotation.unspecialized def curried: T1 ->{this} T2 ->{this} T3 ->{this} R = {
    (x1: T1) => (x2: T2) => (x3: T3) => apply(x1, x2, x3)
  }
  /** Creates a tupled version of this function: instead of 3 arguments,
   *  it accepts a single [[scala.Tuple3]] argument.
   *
   *  @return   a function `f` such that `f((x1, x2, x3)) == f(Tuple3(x1, x2, x3)) == apply(x1, x2, x3)`
   */

  @annotation.unspecialized def tupled: ((T1, T2, T3)) ->{this} R = {
    case ((x1, x2, x3)) => apply(x1, x2, x3)
  }
  override def toString(): String = "<function3>"
}

object Function3 {

  extension [T1, T2, T3, R](f: (T1, T2, T3) => R)
    /** Applies this function to the arguments taken from the context.
     *  @return the result of the function application
     */
    def applyUsing(using v1: T1, v2: T2, v3: T3): R = f(v1, v2, v3)

}

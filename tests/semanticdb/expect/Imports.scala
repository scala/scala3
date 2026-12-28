import scala.util.control.NonFatal
import scala.collection.immutable.{HashMap as HM}

val m: HM[Int, Int] = HM[Int, Int]()

object ZGivens {
  trait AA[T]
  trait EE[T]
}

object Givens {
  trait A
  trait B

  given aa_a: ZGivens.AA[A] = ???
  given ee_b: ZGivens.EE[B] = ???
}

object AGivens {
  given a: Givens.A = ???
  given b: Givens.B = ???
}

import Givens.{A, B}
import ZGivens.{AA, EE}
import AGivens.{given A, given B}
import Givens.{given AA[A], given EE[B]}

import scala.concurrent.ExecutionContext

object Instances {
  given intOrd: Ordering[Int] = ???
  given listOrd: [T: Ordering] => Ordering[List[T]] = ???
  given ec: ExecutionContext = ???
}

import Instances.{given Ordering[?], given ExecutionContext}
import Instances.{intOrd, given Ordering[?]}
import AGivens.given Givens.A
import AGivens.given

object GivenExports {
  export AGivens.{a, given B}
}

object Aliases {
  type IntOrd = Ordering[Int]
}

import Aliases.IntOrd

object Opaques {
  opaque type Meter = Double
  object Meter
}

object Plain {
  class C
}

import Opaques.Meter
import Plain.C

import Givens.{A as GA}
import ZGivens.{AA as _, *}
import scala.Predef.Map

object AllGivenExports {
  export AGivens.given
}

def reflectImports(using q: scala.quoted.Quotes): Unit =
  import q.reflect.{Term, TypeRepr}

object MoreExports {
  export AGivens.{a as aa}
  export Givens.B
  export Plain.C
  export ZGivens.{AA as _, *}
}

class Counter {
  def inc(): Unit = ()
  def inc(n: Int): Unit = ()
}

class Facade(c: Counter) {
  export c.inc
}

object ClasspathExports {
  export scala.util.control.NonFatal
  export scala.runtime.EnumValue
}

class StrOps(x: String) {
  def twice: String = x + x
}

extension (x: String)
  private def strOps = new StrOps(x)
  export strOps.twice

class SeqOps[T](xs: Seq[T]) {
  def firstOr(default: T): T = xs.headOption.getOrElse(default)
}

extension [T](xs: Seq[T])
  private def seqOps = SeqOps(xs)
  export seqOps.firstOr

class Vec(x: Double) {
  def norm: Double = x
  def *(k: Double): Vec = Vec(x * k)
}

class Arrow(v: Vec) {
  export v.{norm as length, *}
}

object UnbracedExports {
  export Givens.B as BB
}

object Annotated {
  @inline def fast: Int = 1
}

object AnnotatedExports {
  export Annotated.fast
}

class IntOps(x: Int) {
  def twice: Int = x * 2
}

extension (x: Int)
  private def intOps = new IntOps(x)
  export intOps.twice

class Arrow2(v: Vec) {
  export v.*
}

object HashMapExports {
  export scala.collection.immutable.HashMap
}

object AnnotExports {
  export annot.Annotations
}

class Reporter(ec: scala.concurrent.ExecutionContext) {
  export ec.reportFailure
}

object Keywords {
  val `type`: Int = 1
}

object KeywordExports {
  export Keywords.{`type`}
}

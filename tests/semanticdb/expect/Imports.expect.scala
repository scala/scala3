import scala.util.control.NonFatal/*->scala::util::control::NonFatal.*/
import scala.collection.immutable.{HashMap/*->scala::collection::immutable::HashMap.*//*->scala::collection::immutable::HashMap#*/ as HM}

val m/*<-_empty_::Imports$package.m.*/: HM/*->scala::collection::immutable::HashMap#*/[Int/*->scala::Int#*/, Int/*->scala::Int#*/] = HM/*->scala::collection::immutable::HashMap.*/[Int/*->scala::Int#*/, Int/*->scala::Int#*/]()

object ZGivens/*<-_empty_::ZGivens.*/ {
  trait AA/*<-_empty_::ZGivens.AA#*/[T/*<-_empty_::ZGivens.AA#[T]*/]
  trait EE/*<-_empty_::ZGivens.EE#*/[T/*<-_empty_::ZGivens.EE#[T]*/]
}

object Givens/*<-_empty_::Givens.*/ {
  trait A/*<-_empty_::Givens.A#*/
  trait B/*<-_empty_::Givens.B#*/

  given aa_a/*<-_empty_::Givens.aa_a.*/: ZGivens/*->_empty_::ZGivens.*/.AA/*->_empty_::ZGivens.AA#*/[A/*->_empty_::Givens.A#*/] = ???/*->scala::Predef.`???`().*/
  given ee_b/*<-_empty_::Givens.ee_b.*/: ZGivens/*->_empty_::ZGivens.*/.EE/*->_empty_::ZGivens.EE#*/[B/*->_empty_::Givens.B#*/] = ???/*->scala::Predef.`???`().*/
}

object AGivens/*<-_empty_::AGivens.*/ {
  given a/*<-_empty_::AGivens.a.*/: Givens/*->_empty_::Givens.*/.A/*->_empty_::Givens.A#*/ = ???/*->scala::Predef.`???`().*/
  given b/*<-_empty_::AGivens.b.*/: Givens/*->_empty_::Givens.*/.B/*->_empty_::Givens.B#*/ = ???/*->scala::Predef.`???`().*/
}

import Givens/*->_empty_::Givens.*/.{A, B}
import ZGivens/*->_empty_::ZGivens.*/.{AA, EE}
import AGivens/*->_empty_::AGivens.*/.{given A, given B}
import Givens/*->_empty_::Givens.*/.{given AA[A], given EE[B]}

import scala.concurrent.ExecutionContext/*->scala::concurrent::ExecutionContext.*//*->scala::concurrent::ExecutionContext#*/

object Instances/*<-_empty_::Instances.*/ {
  given intOrd/*<-_empty_::Instances.intOrd.*/: Ordering/*->scala::package.Ordering#*/[Int/*->scala::Int#*/] = ???/*->scala::Predef.`???`().*/
  given listOrd/*<-_empty_::Instances.listOrd().*/: [T/*<-_empty_::Instances.listOrd().[T]*/: Ordering/*->scala::package.Ordering#*//*->_empty_::Instances.listOrd().[T]*//*<-_empty_::Instances.listOrd().(evidence$1)*/] => Ordering/*->scala::package.Ordering#*/[List/*->scala::package.List#*/[T/*->_empty_::Instances.listOrd().[T]*/]] = ???/*->scala::Predef.`???`().*/
  given ec/*<-_empty_::Instances.ec.*/: ExecutionContext/*->scala::concurrent::ExecutionContext#*/ = ???/*->scala::Predef.`???`().*/
}

import Instances/*->_empty_::Instances.*/.{given Ordering[?], given ExecutionContext}
import Instances/*->_empty_::Instances.*/.{intOrd/*->_empty_::Instances.intOrd.*/, given Ordering[?]}
import AGivens/*->_empty_::AGivens.*/.given Givens.A
import AGivens/*->_empty_::AGivens.*/.given

object GivenExports/*<-_empty_::GivenExports.*/ {
  export AGivens/*->_empty_::AGivens.*/.{a/*<-_empty_::GivenExports.a().*/, given B}
}

object Aliases/*<-_empty_::Aliases.*/ {
  type IntOrd/*<-_empty_::Aliases.IntOrd#*/ = Ordering/*->scala::package.Ordering#*/[Int/*->scala::Int#*/]
}

import Aliases/*->_empty_::Aliases.*/.IntOrd

object Opaques/*<-_empty_::Opaques.*/ {
  opaque type Meter/*<-_empty_::Opaques.Meter#*/ = Double/*->scala::Double#*/
  object Meter/*<-_empty_::Opaques.Meter.*/
}

object Plain/*<-_empty_::Plain.*/ {
  class C/*<-_empty_::Plain.C#*/
}

import Opaques/*->_empty_::Opaques.*/.Meter/*->_empty_::Opaques.Meter.*/
import Plain/*->_empty_::Plain.*/.C/*->_empty_::Plain.C#*/

import Givens/*->_empty_::Givens.*/.{A as GA}
import ZGivens/*->_empty_::ZGivens.*/.{AA as _, *}
import scala.Predef/*->scala::Predef.*/.Map/*->scala::Predef.Map.*/

object AllGivenExports/*<-_empty_::AllGivenExports.*/ {
  export AGivens/*->_empty_::AGivens.*/.given
}

def reflectImports/*<-_empty_::Imports$package.reflectImports().*/(using q/*<-_empty_::Imports$package.reflectImports().(q)*/: scala.quoted.Quotes/*->scala::quoted::Quotes#*/): Unit/*->scala::Unit#*/ =
  import q/*->_empty_::Imports$package.reflectImports().(q)*/.reflect/*->scala::quoted::Quotes#reflect.*/.{Term/*->scala::quoted::Quotes#reflectModule#Term.*/, TypeRepr/*->scala::quoted::Quotes#reflectModule#TypeRepr.*/}

object MoreExports/*<-_empty_::MoreExports.*/ {
  export AGivens/*->_empty_::AGivens.*/.{a as aa}
  export Givens/*->_empty_::Givens.*/.B
  export Plain/*->_empty_::Plain.*/.C
  export ZGivens/*->_empty_::ZGivens.*/.{AA as _, *}
}

class Counter/*<-_empty_::Counter#*/ {
  def inc/*<-_empty_::Counter#inc().*/(): Unit/*->scala::Unit#*/ = ()
  def inc/*<-_empty_::Counter#inc(+1).*/(n/*<-_empty_::Counter#inc(+1).(n)*/: Int/*->scala::Int#*/): Unit/*->scala::Unit#*/ = ()
}

class Facade/*<-_empty_::Facade#*/(c/*<-_empty_::Facade#c.*//*<-_empty_::Facade#`<init>`().(c)*/: Counter/*->_empty_::Counter#*/) {
  export c/*->_empty_::Facade#c.*/.inc
}

object ClasspathExports/*<-_empty_::ClasspathExports.*/ {
  export scala.util.control.NonFatal
  export scala.runtime.EnumValue
}

class StrOps/*<-_empty_::StrOps#*/(x/*<-_empty_::StrOps#x.*//*<-_empty_::StrOps#`<init>`().(x)*/: String/*->java::lang::String#*/) {
  def twice/*<-_empty_::StrOps#twice().*/: String/*->java::lang::String#*/ = x/*->_empty_::StrOps#x.*/ +/*->java::lang::String#`+`().*/ x/*->_empty_::StrOps#x.*/
}

extension (x/*<-_empty_::Imports$package.strOps().(x)*/: String/*->java::lang::String#*/)
  private def strOps/*<-_empty_::Imports$package.strOps().*/ = new StrOps/*->_empty_::StrOps#*/(x/*->_empty_::Imports$package.strOps().(x)*/)
  export strOps/*->_empty_::Imports$package.strOps().*/.twice

class SeqOps/*<-_empty_::SeqOps#*/[T/*<-_empty_::SeqOps#[T]*/](xs/*<-_empty_::SeqOps#xs.*//*<-_empty_::SeqOps#`<init>`().(xs)*/: Seq/*->scala::package.Seq#*/[T/*->_empty_::SeqOps#[T]*/]) {
  def firstOr/*<-_empty_::SeqOps#firstOr().*/(default/*<-_empty_::SeqOps#firstOr().(default)*/: T/*->_empty_::SeqOps#[T]*/): T/*->_empty_::SeqOps#[T]*/ = xs/*->_empty_::SeqOps#xs.*/.headOption/*->scala::collection::IterableOps#headOption().*/.getOrElse/*->scala::Option#getOrElse().*/(default/*->_empty_::SeqOps#firstOr().(default)*/)
}

extension [T/*<-_empty_::Imports$package.seqOps().[T]*/](xs/*<-_empty_::Imports$package.seqOps().(xs)*/: Seq/*->scala::package.Seq#*/[T/*->_empty_::Imports$package.seqOps().[T]*/])
  private def seqOps/*<-_empty_::Imports$package.seqOps().*/ = SeqOps(xs/*->_empty_::Imports$package.seqOps().(xs)*/)
  export seqOps/*->_empty_::Imports$package.seqOps().*/.firstOr

class Vec/*<-_empty_::Vec#*/(x/*<-_empty_::Vec#x.*//*<-_empty_::Vec#`<init>`().(x)*/: Double/*->scala::Double#*/) {
  def norm/*<-_empty_::Vec#norm().*/: Double/*->scala::Double#*/ = x/*->_empty_::Vec#x.*/
  def */*<-_empty_::Vec#`*`().*/(k/*<-_empty_::Vec#`*`().(k)*/: Double/*->scala::Double#*/): Vec/*->_empty_::Vec#*/ = Vec/*->_empty_::Vec#*/(x/*->_empty_::Vec#x.*/ */*->scala::Double#`*`(+6).*/ k/*->_empty_::Vec#`*`().(k)*/)
}

class Arrow/*<-_empty_::Arrow#*/(v/*<-_empty_::Arrow#v.*//*<-_empty_::Arrow#`<init>`().(v)*/: Vec/*->_empty_::Vec#*/) {
  export v/*->_empty_::Arrow#v.*/.{norm as length, */*<-_empty_::Arrow#`*`().*/}
}

object UnbracedExports/*<-_empty_::UnbracedExports.*/ {
  export Givens/*->_empty_::Givens.*/.B as BB
}

object Annotated/*<-_empty_::Annotated.*/ {
  @inline/*->scala::inline#*/ def fast/*<-_empty_::Annotated.fast().*/: Int/*->scala::Int#*/ = 1
}

object AnnotatedExports/*<-_empty_::AnnotatedExports.*/ {
  export Annotated/*->_empty_::Annotated.*/.fast
}

class IntOps/*<-_empty_::IntOps#*/(x/*<-_empty_::IntOps#x.*//*<-_empty_::IntOps#`<init>`().(x)*/: Int/*->scala::Int#*/) {
  def twice/*<-_empty_::IntOps#twice().*/: Int/*->scala::Int#*/ = x/*->_empty_::IntOps#x.*/ */*->scala::Int#`*`(+3).*/ 2
}

extension (x/*<-_empty_::Imports$package.intOps().(x)*/: Int/*->scala::Int#*/)
  private def intOps/*<-_empty_::Imports$package.intOps().*/ = new IntOps/*->_empty_::IntOps#*/(x/*->_empty_::Imports$package.intOps().(x)*/)
  export intOps/*->_empty_::Imports$package.intOps().*/.twice

class Arrow2/*<-_empty_::Arrow2#*/(v/*<-_empty_::Arrow2#v.*//*<-_empty_::Arrow2#`<init>`().(v)*/: Vec/*->_empty_::Vec#*/) {
  export v/*->_empty_::Arrow2#v.*/.*
}

object Keywords/*<-_empty_::Keywords.*/ {
  val `type/*<-_empty_::Keywords.type.*/`: Int/*->scala::Int#*/ = 1
}

object KeywordExports/*<-_empty_::KeywordExports.*/ {
  export Keywords/*->_empty_::Keywords.*/.{`type`}
}

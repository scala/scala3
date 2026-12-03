package flags

import scala.language.experimental.macros

package object p {
  private lazy val x = 1
  protected implicit var y: Int = 2
  def z(pp: Int) = 3
  def m[TT]: Int = macro ???
  abstract class C[+T, -U, V](x: T, y: U, z: V) {
    def this() = this(???, ???, ???)
    def this(t: T) = this(t, ???, ???)
    def w: Int
  }
  type T1 = Int
  type T2[T] = S[T]
  type U <: Int
  type V >: Int
  case object X
  final class Y
  sealed trait Z
  class AA(x: Int, val y: Int, var z: Int)
  class S[@specialized T]
  val List(xs1) = ???
  ??? match { case List(xs2) => ??? }
  ??? match { case _: List[t] => ??? }
  abstract class O1 { type OT; def o1: Int; def o2: Int = 1; val o3: Int = 1 }
  class O2 extends O1 { type OT = Int; def o1 = 2; override def o2 = 3; override val o3 = 4 }
  extension (s: String) def ext1: Int = 0
  object O4 { extension (s: String) def ext2: Int = 0 }
  object O5 { export O4.ext2 }
  class O6 extends O1 { override type OT = String; def o1 = 5 }
  trait O7 extends O1 { abstract override def o1 = super.o1 }
  trait O8[T] { given ord: Ordering[T] = compiletime.deferred }
  class O9 extends O8[Int]
  trait Y6 { def y: Int }
  given (using Int): Y6 with { def y = 1 }
  class C7(using Int)
  val pf: PartialFunction[Int, Int] = { case x => x }
  trait Foo8 { type T; def t: T }
  def f8() = { def g(x: Foo8)(y: x.T = x.t): Int = 1; () }
  def f9() = { case class L(f: Foo8)(val t: f.T); () }
}

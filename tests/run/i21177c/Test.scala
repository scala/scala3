// scalajs: --skip
// (getInterfaces() reflection is not supported in ScalaJS)

// The super call in the mixin forwarder of `m` makes `A` a direct interface of `C`
abstract class B { def m(): Int }
trait T[X] extends B with A[X]
trait U
class C extends T[String] with U

// `A` is only a mixin of the superclass
class D extends A[String]
class E extends D with A[String] with U { override def m(): Int = super[A].m() + 1 }

// All objects are made `java.io.Serializable` by the backend
trait V[X]
object O1
object O2 extends V[String]
object O3 extends V[String] with Serializable
case object O4 extends V[String]

object Test {
  def check(cls: Class[?], expected: String*): Unit = {
    val raw = cls.getInterfaces.toList
    val generic = cls.getGenericInterfaces.toList
    val erased = generic.map {
      case p: java.lang.reflect.ParameterizedType => p.getRawType
      case c => c
    }
    assert(raw == erased, s"$cls: $raw vs $generic")
    assert(generic.map(_.getTypeName).toSet == expected.toSet, s"$cls: $generic")
  }

  def main(args: Array[String]): Unit = {
    check(classOf[C], "A<java.lang.String>", "T<java.lang.String>", "U")
    check(classOf[E], "A<java.lang.String>", "U")
    assert(new C().m() == 1)
    assert(new E().m() == 2)

    check(O1.getClass, "java.io.Serializable")
    check(O2.getClass, "V<java.lang.String>", "java.io.Serializable")
    check(O3.getClass, "V<java.lang.String>", "java.io.Serializable")
    check(O4.getClass, "V<java.lang.String>", "scala.Product", "java.io.Serializable",
      "scala.deriving.Mirror$Singleton")
  }
}

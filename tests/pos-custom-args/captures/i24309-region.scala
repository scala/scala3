import language.experimental.captureChecking
import language.experimental.separationChecking

import caps.*
import caps.unsafe.untrackedCaptures

object Regions:
  class Ref(@untrackedCaptures private var x: Int):
    def get = x
    def set(y: Int) = x = y

  trait Region[R^] extends SharedCapability:
    region: Region[R]^ =>
      def alloc(value: Int): Ref^{R} = Ref(value)

      // The inner function type has to be impure, since the argument
      // closures capture `r1` (the polymorphic function type `[R2^ >: R] => ...`
      // is a function type of its own, which returns the inner function).
      // The polymorphic function type itself also has to be impure, since
      // creating the inner closure captures `r1` as well.
      def subregion[T](f: ([R2^ >: R] => (Region[R2]) => T)^): T =
        val r = new Region[R] {}
        f(r)

      // Variant with an empty term-parameter list after the type binder.
      def subregion2[T](f: ([R2^ >: R] => () => (Region[R2]) => T)^): T =
        val r = new Region[R] {}
        f()(r)


  object Region:
    // The inner function captures the region capability `R` bound by the
    // polymorphic function type.
    def apply[T](f: [R^] => Region[R] ->{R, any} T): T =
      val r = new Region[{}] {}
      f(r)

  @main def main() =
    import Region.*
    Region: [R^] =>
     r1 =>
      val x = r1.subregion: [R2^ >: R] =>
       r2 =>
        val a = r1.alloc(0)
        val b = r2.alloc(0)
        a
      val y = r1.subregion2: [R2^ >: R] =>
       () =>
        r2 =>
         val a = r1.alloc(0)
         val b = r2.alloc(0)
         a
      0

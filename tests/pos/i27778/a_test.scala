// Joint-compilation variant of tests/pos-special/sourcepath-export-clash.
// Files are compiled in name order: this file must come before b_xb.scala, so that the package
// object of `xb` is first completed while inferring the type argument of `so` below.
package xlib:
  object Ops:
    def so[A](a: A): A = a
    def so[A](a: A, i: Int): A = a

package xa:
  import xlib.Ops.*
  object Test:
    def f(): Option[Int] = so(Option(xb.Thing(1).x))

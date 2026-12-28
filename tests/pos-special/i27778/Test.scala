// Compiled with `-sourcepath tests/pos-special/i27778/sourcepath`.
package xlib:
  object Ops:
    def so[A](a: A): A = a
    def so[A](a: A, i: Int): A = a

package xa:
  import xlib.Ops.*
  object Test:
    def f(): Option[Int] = so(Option(xb.Thing(1).x))

//> using options -Yimports:scala,scala.Predef
//
import Predef.{any2stringadd as _, *}

class classic {
  def f[A](x: A) = x + 42 // error
}

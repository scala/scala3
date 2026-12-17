//> using options -Yexplicit-nulls
import language.experimental.errorHandling

object Lib:
  def f(x: String?): String? = x
  def g: String? = "hello"
  trait T:
    def m(x: String?): String?

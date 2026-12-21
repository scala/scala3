package q
import p.*

object Test uses M, N, User:
  def test() =
    val m = M
    val _: Object = m // error
    val g = () => M.f.toString
    val _: () -> String = g // error
    val h: String -> String = User.sneaky // error
    val n = N
    val _: Object^{M} = n // error

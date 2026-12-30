package q
import p.x

object Test uses x:
  def test() =
    val g = () => p.x.read()
    val _: () -> Int = g // error
    val h = () => x.read()
    val _: () -> Int = h // error

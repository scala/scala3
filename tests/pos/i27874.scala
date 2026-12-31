abstract class Focus:
  inline def make(): Any = List.empty[Focus.Seam]
  inline def roundTrip(): Int =
    val token: Focus.Token = Focus.token
    Focus.use(token)

private object Focus:
  type Seam = Int
  class Token
  def token: Token = new Token
  def use(token: Token): Int = 1

class Leaf extends Focus:
  def go = make()
  def go2 = roundTrip()

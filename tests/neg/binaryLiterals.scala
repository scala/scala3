
object Test:
  val x = 0b1__0000_0000_0000_0000__0000_0000_0000_0000 // error: number too large
  val X = 0B1__0000_0000_0000_0000__0000_0000_0000_0000 // error: number too large
  val y = 0b1__0000_0000_0000_0000__0000_0000_0000_0000__0000_0000_0000_0000__0000_0000_0000_0000L // error: number too large
  val Y = 0B1__0000_0000_0000_0000__0000_0000_0000_0000__0000_0000_0000_0000__0000_0000_0000_0000L // error: number too large
  def z1 = 0b // error: invalid literal number
  def z2 = 0b2 // error: invalid literal number
  def z3 = 0b12 // error: invalid literal number
  def z4 = 0b1b // error: invalid literal number

package example

class Operators:
  class User:
    def ::(name: String): String = name
    def +:(name: => String): String = name

  class Vec(val x: Int):
    def unary_- : Vec = Vec(-x)
    def unary_! : Boolean = x == 0

  extension (v: Vec) def unary_~ : Vec = v

  implicit class VecOps(v: Vec):
    def unary_+ : Vec = v

  def mk(): String = ""

  val user = User()
  val vec = Vec(1)

  val rightAssoc = "" :: user
  val rightAssocImpure = mk() :: user
  val rightAssocByName = "" +: user
  val rightAssocChain = 1 :: 2 :: Nil
  val rightAssocTuple = (1, 2) +: List((3, 4))
  val rightAssocConversion = 'a' +: "bc"
  val rightAssocList = List(1) ::: Nil
  val rightAssocParens = "" :: (user)

  val prefix = -vec
  val prefixBoolean = !vec
  val prefixParens = !(vec.x == 1)
  val prefixOfSelect = -vec.x
  val prefixExplicit = vec.unary_-
  val prefixExtension = ~vec
  val prefixConversion = +vec

  val parensQualifier = (vec.x + 1).toString

  class Box[T](val t: T)
  extension [T](b: Box[T]) def unary_- : Box[T] = b
  val box = Box(1)
  val prefixGenericExtension = -box

  val meters = Units.Meters(1)
  val prefixOpaqueExtension = -meters

object Units:
  opaque type Meters = Int
  object Meters:
    def apply(i: Int): Meters = i
    extension (m: Meters) def unary_- : Meters = -m
    extension (d: Int) def +:(m: Meters): Meters = d + m

object OpaqueCalls:
  val rightAssocOpaqueExtension = 1 +: Units.Meters(1)

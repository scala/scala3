package example

class Operators/*<-example::Operators#*/:
  class User/*<-example::Operators#User#*/:
    def ::/*<-example::Operators#User#`::`().*/(name/*<-example::Operators#User#`::`().(name)*/: String/*->scala::Predef.String#*/): String/*->scala::Predef.String#*/ = name/*->example::Operators#User#`::`().(name)*/
    def +:/*<-example::Operators#User#`+:`().*/(name/*<-example::Operators#User#`+:`().(name)*/: => String/*->scala::Predef.String#*/): String/*->scala::Predef.String#*/ = name/*->example::Operators#User#`+:`().(name)*/

  class Vec/*<-example::Operators#Vec#*/(val x/*<-example::Operators#Vec#x.*//*<-example::Operators#Vec#`<init>`().(x)*/: Int/*->scala::Int#*/):
    def unary_-/*<-example::Operators#Vec#`unary_-`().*/ : Vec/*->example::Operators#Vec#*/ = Vec/*->example::Operators#Vec#*/(-/*->scala::Int#`unary_-`().*/x/*->example::Operators#Vec#x.*/)
    def unary_!/*<-example::Operators#Vec#`unary_!`().*/ : Boolean/*->scala::Boolean#*/ = x/*->example::Operators#Vec#x.*/ ==/*->scala::Int#`==`(+3).*/ 0

  extension (v/*<-example::Operators#`unary_~`().(v)*/: Vec/*->example::Operators#Vec#*/) def unary_~/*<-example::Operators#`unary_~`().*/ : Vec/*->example::Operators#Vec#*/ = v/*->example::Operators#`unary_~`().(v)*/

  implicit class VecOps/*<-example::Operators#VecOps#*/(v/*<-example::Operators#VecOps#v.*//*<-example::Operators#VecOps#`<init>`().(v)*/: Vec/*->example::Operators#Vec#*/):
    def unary_+/*<-example::Operators#VecOps#`unary_+`().*/ : Vec/*->example::Operators#Vec#*/ = v/*->example::Operators#VecOps#v.*/

  def mk/*<-example::Operators#mk().*/(): String/*->scala::Predef.String#*/ = ""

  val user/*<-example::Operators#user.*/ = User/*->example::Operators#User#*/()
  val vec/*<-example::Operators#vec.*/ = Vec/*->example::Operators#Vec#*/(1)

  val rightAssoc/*<-example::Operators#rightAssoc.*/ = "" ::/*->example::Operators#User#`::`().*/ user/*->example::Operators#user.*/
  val rightAssocImpure/*<-example::Operators#rightAssocImpure.*/ = mk/*->example::Operators#mk().*/() ::/*->example::Operators#User#`::`().*/ user/*->example::Operators#user.*/
  val rightAssocByName/*<-example::Operators#rightAssocByName.*/ = "" +:/*->example::Operators#User#`+:`().*/ user/*->example::Operators#user.*/
  val rightAssocChain/*<-example::Operators#rightAssocChain.*/ = 1 ::/*->scala::collection::immutable::List#`::`().*/ 2 ::/*->scala::collection::immutable::List#`::`().*/ Nil/*->scala::package.Nil.*/
  val rightAssocTuple/*<-example::Operators#rightAssocTuple.*/ = (1, 2) +:/*->scala::collection::SeqOps#`+:`().*/ List/*->scala::package.List.*/((3, 4))
  val rightAssocConversion/*<-example::Operators#rightAssocConversion.*/ = 'a' +:/*->scala::collection::StringOps#`+:`(+1).*/ "bc"
  val rightAssocList/*<-example::Operators#rightAssocList.*/ = List/*->scala::package.List.*/(1) :::/*->scala::collection::immutable::List#`:::`().*/ Nil/*->scala::package.Nil.*/
  val rightAssocParens/*<-example::Operators#rightAssocParens.*/ = "" ::/*->example::Operators#User#`::`().*/ (user/*->example::Operators#user.*/)

  val prefix/*<-example::Operators#prefix.*/ = -/*->example::Operators#Vec#`unary_-`().*/vec/*->example::Operators#vec.*/
  val prefixBoolean/*<-example::Operators#prefixBoolean.*/ = !/*->example::Operators#Vec#`unary_!`().*/vec/*->example::Operators#vec.*/
  val prefixParens/*<-example::Operators#prefixParens.*/ = !/*->scala::Boolean#`unary_!`().*/(vec/*->example::Operators#vec.*/.x/*->example::Operators#Vec#x.*/ ==/*->scala::Int#`==`(+3).*/ 1)
  val prefixOfSelect/*<-example::Operators#prefixOfSelect.*/ = -/*->scala::Int#`unary_-`().*/vec/*->example::Operators#vec.*/.x/*->example::Operators#Vec#x.*/
  val prefixExplicit/*<-example::Operators#prefixExplicit.*/ = vec/*->example::Operators#vec.*/.unary_-/*->example::Operators#Vec#`unary_-`().*/
  val prefixExtension/*<-example::Operators#prefixExtension.*/ = ~/*->example::Operators#`unary_~`().*/vec/*->example::Operators#vec.*/
  val prefixConversion/*<-example::Operators#prefixConversion.*/ = +/*->example::Operators#VecOps#`unary_+`().*/vec/*->example::Operators#vec.*/

  val parensQualifier/*<-example::Operators#parensQualifier.*/ = (vec/*->example::Operators#vec.*/.x/*->example::Operators#Vec#x.*/ +/*->scala::Int#`+`(+4).*/ 1).toString/*->scala::Any#toString().*/

  class Box/*<-example::Operators#Box#*/[T/*<-example::Operators#Box#[T]*/](val t/*<-example::Operators#Box#t.*//*<-example::Operators#Box#`<init>`().(t)*/: T/*->example::Operators#Box#[T]*/)
  extension [T/*<-example::Operators#`unary_-`().[T]*/](b/*<-example::Operators#`unary_-`().(b)*/: Box/*->example::Operators#Box#*/[T/*->example::Operators#`unary_-`().[T]*/]) def unary_-/*<-example::Operators#`unary_-`().*/ : Box/*->example::Operators#Box#*/[T/*->example::Operators#`unary_-`().[T]*/] = b/*->example::Operators#`unary_-`().(b)*/
  val box/*<-example::Operators#box.*/ = Box(1)
  val prefixGenericExtension/*<-example::Operators#prefixGenericExtension.*/ = -/*->example::Operators#`unary_-`().*/box/*->example::Operators#box.*/

  val meters/*<-example::Operators#meters.*/ = Units/*->example::Units.*/.Meters/*->example::Units.Meters.*/(1)
  val prefixOpaqueExtension/*<-example::Operators#prefixOpaqueExtension.*/ = -/*->example::Units.Meters.`unary_-`().*/meters/*->example::Operators#meters.*/

object Units/*<-example::Units.*/:
  opaque type Meters/*<-example::Units.Meters#*/ = Int/*->scala::Int#*/
  object Meters/*<-example::Units.Meters.*/:
    def apply/*<-example::Units.Meters.apply().*/(i/*<-example::Units.Meters.apply().(i)*/: Int/*->scala::Int#*/): Meters/*->example::Units.Meters#*/ = i/*->example::Units.Meters.apply().(i)*/
    extension (m/*<-example::Units.Meters.`unary_-`().(m)*/: Meters/*->example::Units.Meters#*/) def unary_-/*<-example::Units.Meters.`unary_-`().*/ : Meters/*->example::Units.Meters#*/ = -/*->scala::Int#`unary_-`().*/m/*->example::Units.Meters.`unary_-`().(m)*/
    extension (d/*<-example::Units.Meters.`+:`().(d)*/: Int/*->scala::Int#*/) def +:/*<-example::Units.Meters.`+:`().*/(m/*<-example::Units.Meters.`+:`().(m)*/: Meters/*->example::Units.Meters#*/): Meters/*->example::Units.Meters#*/ = d/*->example::Units.Meters.`+:`().(d)*/ +/*->scala::Int#`+`(+4).*/ m/*->example::Units.Meters.`+:`().(m)*/

object OpaqueCalls/*<-example::OpaqueCalls.*/:
  val rightAssocOpaqueExtension/*<-example::OpaqueCalls.rightAssocOpaqueExtension.*/ = 1 +:/*->example::Units.Meters.`+:`().*/ Units/*->example::Units.*/.Meters/*->example::Units.Meters.*/(1)

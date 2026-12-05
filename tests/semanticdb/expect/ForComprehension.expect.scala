package example

class ForComprehension/*<-example::ForComprehension#*/ {
  for {
    a/*<-local0*/ <- List/*->scala::package.List.*/(1)
    b/*<-local1*/ <- List/*->scala::package.List.*/(1)
    if b/*->local1*/ >/*->scala::Int#`>`(+3).*/ 1
    c/*<-local2*/ = a/*->local0*/ +/*->scala::Int#`+`(+4).*/ b/*->local1*/
  } yield (a/*->local0*/, b/*->local1*/, c/*->local2*/)
  for {
    a/*<-local3*/ <- List/*->scala::package.List.*/(1)
    b/*<-local4*/ <- List/*->scala::package.List.*/(a/*->local3*/)
    if (
      a/*->local3*/,
      b/*->local4*/
    ) ==/*->scala::Any#`==`().*/ (1, 2)
    (
      c/*<-local6*/,
      d/*<-local7*/
    ) <- List/*->scala::package.List.*/((a/*->local3*/, b/*->local4*/))
    if (
      a/*->local3*/,
      b/*->local4*/,
      c/*->local6*/,
      d/*->local7*/
    ) ==/*->scala::Any#`==`().*/ (1, 2, 3, 4)
    e/*<-local8*//*->local8*/ = (
      a/*->local3*/,
      b/*->local4*/,
      c/*->local6*/,
      d/*->local7*/
    )
    if e/*->local8*/ ==/*->scala::Any#`==`().*/ (1, 2, 3, 4)
    f/*<-local9*/ <- List/*->scala::package.List.*/(e/*->local8*/)
  } yield {
    (
      a/*->local3*/,
      b/*->local4*/,
      c/*->local6*/,
      d/*->local7*/,
      e/*->local8*/,
      f/*->local9*/
    )
  }
  for x/*<-local10*/ <- List/*->scala::package.List.*/(1) yield x/*->local10*/ +/*->scala::Int#`+`(+4).*/ 1
  for x/*<-local11*/ <- List/*->scala::package.List.*/(1) do println/*->scala::Predef.println(+1).*/(x/*->local11*/)
  for x/*<-local12*/ <- List/*->scala::package.List.*/(1); y/*<-local13*/ <- List/*->scala::package.List.*/(x/*->local12*/) yield x/*->local12*/ +/*->scala::Int#`+`(+4).*/ y/*->local13*/
  for x/*<-local14*/ <- List/*->scala::package.List.*/(1) if x/*->local14*/ >/*->scala::Int#`>`(+3).*/ 0 yield x/*->local14*/ +/*->scala::Int#`+`(+4).*/ 1
  for x/*<-local15*/ <- List/*->scala::package.List.*/(1); y/*<-local16*/ = x/*->local15*/ +/*->scala::Int#`+`(+4).*/ 1; z/*<-local17*/ <- List/*->scala::package.List.*/(y/*->local16*/) yield z/*->local17*/
  for (a/*<-local19*/, b/*<-local20*/) <- List/*->scala::package.List.*/((1, 2)) yield a/*->local19*/ +/*->scala::Int#`+`(+4).*/ b/*->local20*/
  for case Some/*->scala::Some.*/(a/*<-local22*/) <- List/*->scala::package.List.*/(Option/*->scala::Option.*/(1)) yield a/*->local22*/
  for c/*<-local23*/ <- "ab" do println/*->scala::Predef.println(+1).*/(c/*->local23*/)
  for x/*<-local24*/ <- List/*->scala::package.List.*/(1) yield for y/*<-local25*/ <- List/*->scala::package.List.*/(x/*->local24*/) yield y/*->local25*/
  for x/*<-local26*/ <- List/*->scala::package.List.*/(1) yield x/*->local26*/
  for x/*<-local27*/ <- (Li/*->scala::collection::immutable::List#map().*/st/*->scala::package.List.*/(1)) yield x/*->local27*/
  for x/*<-local29*/ <- (fo/*->scala::collection::immutable::List#map().*/r y/*<-local28*/ <- List/*->scala::package.List.*/(1) yield y/*->local28*/) yield x/*->local29*/
  for y/*<-local30*/ = 1; x/*<-local31*/ <- List/*->scala::package.List.*/(y/*->local30*/) yield x/*->local31*/
  for x/*<-local32*//*->local32*/ <- List/*->scala::package.List.*/(1); y/*<-local33*//*->local33*/ = x/*->local32*/; if y/*->local33*/ >/*->scala::Int#`>`(+3).*/ 0 yield y/*->local33*/
  for x/*<-local35*/ <- Array/*->scala::Array.*/(1) yield x/*->local35*/
  for x/*<-local37*/ <- List/*->scala::package.List.*/(1).map/*->scala::collection::immutable::List#map().*/(i/*<-local36*/ => i/*->local36*/) yield x/*->local37*/
  for r/*<-local38*/ <- List/*->scala::package.List.*/(Array/*->scala::Array.*/(1)); x/*<-local39*/ <- r/*->local38*/ yield x/*->local39*/
  for x/*<-local40*/ <- List/*->scala::package.List.*/(1) yield for y/*<-local41*/ = x/*->local40*/; z/*<-local42*/ <- List/*->scala::package.List.*/(y/*->local41*/) yield z/*->local42*/
  for p/*<-local43*/ <- List/*->scala::package.List.*/((1, 2)) yield p/*->local43*/ match { case (a/*<-local44*/, b/*<-local45*/) => a/*->local44*/ +/*->scala::Int#`+`(+4).*/ b/*->local45*/ }
  for case Some/*->scala::Some.*/(a/*<-local47*/) <- List/*->scala::package.List.*/(Option/*->scala::Option.*/(1)) if a/*->local47*/ >/*->scala::Int#`>`(+3).*/ 0 yield a/*->local47*/
  for x/*<-local48*//*->local48*/ <- Array/*->scala::Array.*/(1); y/*<-local49*//*->local49*/ = x/*->local48*/; if y/*->local49*/ >/*->scala::Int#`>`(+3).*/ 0 yield y/*->local49*/
  for x/*<-local53*/ <- (fo/*->scala::collection::immutable::List#map().*/r y/*<-local51*/ = 1; z/*<-local52*/ <- List/*->scala::package.List.*/(y/*->local51*/) yield z/*->local52*/) yield x/*->local53*/
  for x/*<-local54*/ <- List/*->scala::package.List.*/(1); y/*<-local56*/ = (for z/*<-local55*/ <- List/*->scala::package.List.*/(x/*->local54*/) yield z/*->local55*/); w/*<-local57*/ <- y/*->local56*/ yield w/*->local57*/
  for y/*<-local59*/ = (for z/*<-local58*/ <- List/*->scala::package.List.*/(1) yield z/*->local58*/); x/*<-local60*/ <- y/*->local59*/ yield x/*->local60*/

  def arrayView/*<-example::ForComprehension#arrayView().*/: Seq/*->scala::package.Seq#*/[Int/*->scala::Int#*/] = for x/*<-local61*/ <- Array/*->scala::Array.*/(1) yield x/*->local61*/

  def arrayBlock/*<-example::ForComprehension#arrayBlock().*/: Seq/*->scala::package.Seq#*/[Int/*->scala::Int#*/] = for y/*<-local62*/ = 1; x/*<-local63*/ <- Array/*->scala::Array.*/(y/*->local62*/) yield x/*->local63*/

  def checkWithImplicits/*<-example::ForComprehension#checkWithImplicits().*/(using scala.concurrent.ExecutionContext/*->scala::concurrent::ExecutionContext#*/) =
    for case Some/*->scala::Some.*/(a/*<-local65*/) <- scala.concurrent.Future/*->scala::concurrent::Future.*/(Option/*->scala::Option.*/(1)) yield a/*->local65*/

  def usingBlock/*<-example::ForComprehension#usingBlock().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/) =
    import ForComprehension/*->example::ForComprehension.*/.Box/*->example::ForComprehension.Box#*/
    for y/*<-local66*/ = 1; a/*<-local67*/ <- Box(y/*->local66*/) yield a/*->local67*/

  def unitFor/*<-example::ForComprehension#unitFor().*/(): Unit/*->scala::Unit#*/ = for y/*<-local68*/ = 1; x/*<-local69*/ <- List/*->scala::package.List.*/(y/*->local68*/) yield x/*->local69*/

  def refinedTypeArg/*<-example::ForComprehension#refinedTypeArg().*/ = for x/*<-local70*/ <- List/*->scala::package.List.*/(1) yield ForComprehension/*->example::ForComprehension.*/.mk/*->example::ForComprehension.mk().*/(x/*->local70*/)

  def refinedTypeArgParens/*<-example::ForComprehension#refinedTypeArgParens().*/ = for x/*<-local72*/ <- (Li/*->scala::collection::immutable::List#map().*/st/*->scala::package.List.*/(1)) yield ForComprehension/*->example::ForComprehension.*/.mk/*->example::ForComprehension.mk().*/(x/*->local72*/)

  def viewWithImplicits/*<-example::ForComprehension#viewWithImplicits().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/) =
    import ForComprehension/*->example::ForComprehension.*/.{Plain/*->example::ForComprehension.Plain#*/, toPlainOps/*->example::ForComprehension.toPlainOps().*/}
    for x/*<-local74*//*->local74*/ <- Plain(1); y/*<-local75*//*->local75*/ = x/*->local74*/; if y/*->local75*/ >/*->scala::Int#`>`(+3).*/ 0 yield y/*->local75*/

  def givenExtension/*<-example::ForComprehension#givenExtension().*/ =
    import ForComprehension/*->example::ForComprehension.*/.{G/*->example::ForComprehension.G#*/, given}
    for x/*<-local77*/ <- G(1)/*->example::ForComprehension.Functor#map().*/ yield x/*->local77*/

  def usingArgs/*<-example::ForComprehension#usingArgs().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/) =
    import ForComprehension/*->example::ForComprehension.*/.Box/*->example::ForComprehension.Box#*/
    for a/*<-local78*/ <- Box(1); b/*<-local79*/ <- Box(a/*->local78*/) yield a/*->local78*/ +/*->scala::Int#`+`(+4).*/ b/*->local79*/

  def extensions/*<-example::ForComprehension#extensions().*/ =
    import ForComprehension/*->example::ForComprehension.*/.{Opt/*->example::ForComprehension.Opt#*/, map/*->example::ForComprehension.map().*/, flatMap/*->example::ForComprehension.flatMap().*/}
    for a/*<-local80*/ <- Opt(1)/*->example::ForComprehension.flatMap().*/; b/*<-local81*/ <- Opt(a)/*->example::ForComprehension.map().*//*->local80*/ yield a/*->local80*/ +/*->scala::Int#`+`(+4).*/ b/*->local81*/
    for a/*<-local82*/ <- (Op/*->example::ForComprehension.map().*/t(1)) yield a/*->local82*/
    for a/*<-local83*/ <- (
 /*->example::ForComprehension.map().*/     Opt(1)
    ) yield a/*->local83*/
}

object ForComprehension/*<-example::ForComprehension.*/ {
  class Ctx/*<-example::ForComprehension.Ctx#*/
  class Box/*<-example::ForComprehension.Box#*/[A/*<-example::ForComprehension.Box#[A]*/](val a/*<-example::ForComprehension.Box#a.*//*<-example::ForComprehension.Box#`<init>`().(a)*/: A/*->example::ForComprehension.Box#[A]*/) {
    def map/*<-example::ForComprehension.Box#map().*/[B/*<-example::ForComprehension.Box#map().[B]*/](f/*<-example::ForComprehension.Box#map().(f)*/: A/*->example::ForComprehension.Box#[A]*/ => B/*->example::ForComprehension.Box#map().[B]*/)(using Ctx/*->example::ForComprehension.Ctx#*/): Box/*->example::ForComprehension.Box#*/[B/*->example::ForComprehension.Box#map().[B]*/] = Box(f/*->example::ForComprehension.Box#map().(f)*/(a/*->example::ForComprehension.Box#a.*/))
    def flatMap/*<-example::ForComprehension.Box#flatMap().*/[B/*<-example::ForComprehension.Box#flatMap().[B]*/](f/*<-example::ForComprehension.Box#flatMap().(f)*/: A/*->example::ForComprehension.Box#[A]*/ => Box/*->example::ForComprehension.Box#*/[B/*->example::ForComprehension.Box#flatMap().[B]*/])(using Ctx/*->example::ForComprehension.Ctx#*/): Box/*->example::ForComprehension.Box#*/[B/*->example::ForComprehension.Box#flatMap().[B]*/] = f/*->example::ForComprehension.Box#flatMap().(f)*/(a/*->example::ForComprehension.Box#a.*/)
  }
  class Opt/*<-example::ForComprehension.Opt#*/[A/*<-example::ForComprehension.Opt#[A]*/](val a/*<-example::ForComprehension.Opt#a.*//*<-example::ForComprehension.Opt#`<init>`().(a)*/: A/*->example::ForComprehension.Opt#[A]*/)
  extension [A/*<-example::ForComprehension.map().[A]*//*<-example::ForComprehension.flatMap().[A]*//*<-example::ForComprehension.twice().[A]*/](o/*<-example::ForComprehension.map().(o)*//*<-example::ForComprehension.flatMap().(o)*//*<-example::ForComprehension.twice().(o)*/: Opt/*->example::ForComprehension.Opt#*/[A/*->example::ForComprehension.map().[A]*//*->example::ForComprehension.flatMap().[A]*//*->example::ForComprehension.twice().[A]*/]) {
    def map/*<-example::ForComprehension.map().*/[B/*<-example::ForComprehension.map().[B]*/](f/*<-example::ForComprehension.map().(f)*/: A/*->example::ForComprehension.map().[A]*/ => B/*->example::ForComprehension.map().[B]*/): Opt/*->example::ForComprehension.Opt#*/[B/*->example::ForComprehension.map().[B]*/] = Opt(f/*->example::ForComprehension.map().(f)*/(o/*->example::ForComprehension.map().(o)*/.a/*->example::ForComprehension.Opt#a.*/))
    def flatMap/*<-example::ForComprehension.flatMap().*/[B/*<-example::ForComprehension.flatMap().[B]*/](f/*<-example::ForComprehension.flatMap().(f)*/: A/*->example::ForComprehension.flatMap().[A]*/ => Opt/*->example::ForComprehension.Opt#*/[B/*->example::ForComprehension.flatMap().[B]*/]): Opt/*->example::ForComprehension.Opt#*/[B/*->example::ForComprehension.flatMap().[B]*/] = f/*->example::ForComprehension.flatMap().(f)*/(o/*->example::ForComprehension.flatMap().(o)*/.a/*->example::ForComprehension.Opt#a.*/)
    def twice/*<-example::ForComprehension.twice().*/: Opt/*->example::ForComprehension.Opt#*/[A/*->example::ForComprehension.twice().[A]*/] = map/*->example::ForComprehension.map().*/(x/*<-local84*/ => x/*->local84*/)
  }
  trait Foo/*<-example::ForComprehension.Foo#*/ { type T/*<-example::ForComprehension.Foo#T#*/ }
  def mk/*<-example::ForComprehension.mk().*/(i/*<-example::ForComprehension.mk().(i)*/: Int/*->scala::Int#*/): Foo/*->example::ForComprehension.Foo#*/ { type T/*<-local85*/ = Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  class Plain/*<-example::ForComprehension.Plain#*/[A/*<-example::ForComprehension.Plain#[A]*/](val a/*<-example::ForComprehension.Plain#a.*//*<-example::ForComprehension.Plain#`<init>`().(a)*/: A/*->example::ForComprehension.Plain#[A]*/) {
    def map/*<-example::ForComprehension.Plain#map().*/[B/*<-example::ForComprehension.Plain#map().[B]*/](f/*<-example::ForComprehension.Plain#map().(f)*/: A/*->example::ForComprehension.Plain#[A]*/ => B/*->example::ForComprehension.Plain#map().[B]*/): Plain/*->example::ForComprehension.Plain#*/[B/*->example::ForComprehension.Plain#map().[B]*/] = Plain(f/*->example::ForComprehension.Plain#map().(f)*/(a/*->example::ForComprehension.Plain#a.*/))
  }
  class PlainOps/*<-example::ForComprehension.PlainOps#*/[A/*<-example::ForComprehension.PlainOps#[A]*/](p/*<-example::ForComprehension.PlainOps#p.*//*<-example::ForComprehension.PlainOps#`<init>`().(p)*/: Plain/*->example::ForComprehension.Plain#*/[A/*->example::ForComprehension.PlainOps#[A]*/]) {
    def withFilter/*<-example::ForComprehension.PlainOps#withFilter().*/(f/*<-example::ForComprehension.PlainOps#withFilter().(f)*/: A/*->example::ForComprehension.PlainOps#[A]*/ => Boolean/*->scala::Boolean#*/): Plain/*->example::ForComprehension.Plain#*/[A/*->example::ForComprehension.PlainOps#[A]*/] = p/*->example::ForComprehension.PlainOps#p.*/
  }
  import scala.language/*->scala::language.*/.implicitConversions/*->scala::language.implicitConversions.*/
  implicit def toPlainOps/*<-example::ForComprehension.toPlainOps().*/[A/*<-example::ForComprehension.toPlainOps().[A]*/](p/*<-example::ForComprehension.toPlainOps().(p)*/: Plain/*->example::ForComprehension.Plain#*/[A/*->example::ForComprehension.toPlainOps().[A]*/])(implicit c/*<-example::ForComprehension.toPlainOps().(c)*/: Ctx/*->example::ForComprehension.Ctx#*/): PlainOps/*->example::ForComprehension.PlainOps#*/[A/*->example::ForComprehension.toPlainOps().[A]*/] = PlainOps(p/*->example::ForComprehension.toPlainOps().(p)*/)
  class G/*<-example::ForComprehension.G#*/[A/*<-example::ForComprehension.G#[A]*/](val a/*<-example::ForComprehension.G#a.*//*<-example::ForComprehension.G#`<init>`().(a)*/: A/*->example::ForComprehension.G#[A]*/)
  trait Functor/*<-example::ForComprehension.Functor#*/[F/*<-example::ForComprehension.Functor#[F]*/[_]] {
    extension [A/*<-example::ForComprehension.Functor#map().[A]*/](fa/*<-example::ForComprehension.Functor#map().(fa)*/: F/*->example::ForComprehension.Functor#[F]*/[A/*->example::ForComprehension.Functor#map().[A]*/]) def map/*<-example::ForComprehension.Functor#map().*/[B/*<-example::ForComprehension.Functor#map().[B]*/](f/*<-example::ForComprehension.Functor#map().(f)*/: A/*->example::ForComprehension.Functor#map().[A]*/ => B/*->example::ForComprehension.Functor#map().[B]*/): F/*->example::ForComprehension.Functor#[F]*/[B/*->example::ForComprehension.Functor#map().[B]*/]
  }
  given Functor/*->example::ForComprehension.Functor#*/[G] = /*<-local91*/new Functor/*->example::ForComprehension.Functor#*/[G] {
    extension [A/*<-local86*/](fa/*<-local87*/: G/*->example::ForComprehension.G#*/[A/*->local86*/]) def map/*<-local90*/[B/*<-local88*/](f/*<-local89*/: A/*->local86*/ => B/*->local88*/): G/*->example::ForComprehension.G#*/[B/*->local88*/] = G(f/*->local89*/(fa/*->local87*/.a/*->example::ForComprehension.G#a.*/))
  }
}

package example

class ForComprehension/*<-example::ForComprehension#*/ {
  for {
    a/*<-local1*/ <- List/*->scala::package.List.*/(1)
    b/*<-local0*/ <- List/*->scala::package.List.*/(1)
    if b/*->local0*/ >/*->scala::Int#`>`(+3).*/ 1
    c/*<-local2*/ = a/*->local1*/ +/*->scala::Int#`+`(+4).*/ b/*->local0*/
  } yield (a/*->local1*/, b/*->local0*/, c/*->local2*/)
  for {
    a/*<-local6*/ <- List/*->scala::package.List.*/(1)
    b/*<-local3*/ <- List/*->scala::package.List.*/(a/*->local6*/)
    if (
      a/*->local6*/,
      b/*->local3*/
    ) ==/*->scala::Any#`==`().*/ (1, 2)
    (
      c/*<-local7*/,
      d/*<-local8*/
    ) <- List/*->scala::package.List.*/((a/*->local6*/, b/*->local3*/))
    if (
      a/*->local6*/,
      b/*->local3*/,
      c/*->local7*/,
      d/*->local8*/
    ) ==/*->scala::Any#`==`().*/ (1, 2, 3, 4)
    e/*<-local9*//*->local9*/ = (
      a/*->local6*/,
      b/*->local3*/,
      c/*->local7*/,
      d/*->local8*/
    )
    if e/*->local9*/ ==/*->scala::Any#`==`().*/ (1, 2, 3, 4)
    f/*<-local5*/ <- List/*->scala::package.List.*/(e/*->local9*/)
  } yield {
    (
      a/*->local6*/,
      b/*->local3*/,
      c/*->local7*/,
      d/*->local8*/,
      e/*->local9*/,
      f/*->local5*/
    )
  }
  for x/*<-local10*/ <- List/*->scala::package.List.*/(1) yield x/*->local10*/ +/*->scala::Int#`+`(+4).*/ 1
  for x/*<-local11*/ <- List/*->scala::package.List.*/(1) do println/*->scala::Predef.println(+1).*/(x/*->local11*/)
  for x/*<-local13*/ <- List/*->scala::package.List.*/(1); y/*<-local12*/ <- List/*->scala::package.List.*/(x/*->local13*/) yield x/*->local13*/ +/*->scala::Int#`+`(+4).*/ y/*->local12*/
  for x/*<-local14*/ <- List/*->scala::package.List.*/(1) if x/*->local14*/ >/*->scala::Int#`>`(+3).*/ 0 yield x/*->local14*/ +/*->scala::Int#`+`(+4).*/ 1
  for x/*<-local16*/ <- List/*->scala::package.List.*/(1); y/*<-local17*/ = x/*->local16*/ +/*->scala::Int#`+`(+4).*/ 1; z/*<-local15*/ <- List/*->scala::package.List.*/(y/*->local17*/) yield z/*->local15*/
  for (a/*<-local19*/, b/*<-local20*/) <- List/*->scala::package.List.*/((1, 2)) yield a/*->local19*/ +/*->scala::Int#`+`(+4).*/ b/*->local20*/
  for case Some/*->scala::Some.*/(a/*<-local22*/) <- List/*->scala::package.List.*/(Option/*->scala::Option.*/(1)) yield a/*->local22*/
  for c/*<-local23*/ <- "ab" do println/*->scala::Predef.println(+1).*/(c/*->local23*/)
  for x/*<-local24*/ <- List/*->scala::package.List.*/(1) yield for y/*<-local25*/ <- List/*->scala::package.List.*/(x/*->local24*/) yield y/*->local25*/
  for x/*<-local26*/ <- List/*->scala::package.List.*/(1) yield x/*->local26*/
  for x/*<-local27*/ <- (Li/*->scala::collection::immutable::List#map().*/st/*->scala::package.List.*/(1)) yield x/*->local27*/
  for x/*<-local28*/ <- (fo/*->scala::collection::immutable::List#map().*/r y/*<-local29*/ <- List/*->scala::package.List.*/(1) yield y/*->local29*/) yield x/*->local28*/
  for y/*<-local31*/ = 1; x/*<-local30*/ <- List/*->scala::package.List.*/(y/*->local31*/) yield x/*->local30*/
  for x/*<-local32*//*->local32*/ <- List/*->scala::package.List.*/(1); y/*<-local34*//*->local34*/ = x/*->local32*/; if y/*->local34*/ >/*->scala::Int#`>`(+3).*/ 0 yield y/*->local34*/
  for x/*<-local35*/ <- Array/*->scala::Array.*/(1) yield x/*->local35*/
  for x/*<-local36*/ <- List/*->scala::package.List.*/(1).map/*->scala::collection::immutable::List#map().*/(i/*<-local37*/ => i/*->local37*/) yield x/*->local36*/
  for r/*<-local39*/ <- List/*->scala::package.List.*/(Array/*->scala::Array.*/(1)); x/*<-local38*/ <- r/*->local39*/ yield x/*->local38*/
  for x/*<-local40*/ <- List/*->scala::package.List.*/(1) yield for y/*<-local42*/ = x/*->local40*/; z/*<-local41*/ <- List/*->scala::package.List.*/(y/*->local42*/) yield z/*->local41*/
  for p/*<-local43*/ <- List/*->scala::package.List.*/((1, 2)) yield p/*->local43*/ match { case (a/*<-local44*/, b/*<-local45*/) => a/*->local44*/ +/*->scala::Int#`+`(+4).*/ b/*->local45*/ }
  for case Some/*->scala::Some.*/(a/*<-local47*/) <- List/*->scala::package.List.*/(Option/*->scala::Option.*/(1)) if a/*->local47*/ >/*->scala::Int#`>`(+3).*/ 0 yield a/*->local47*/
  for x/*<-local48*//*->local48*/ <- Array/*->scala::Array.*/(1); y/*<-local50*//*->local50*/ = x/*->local48*/; if y/*->local50*/ >/*->scala::Int#`>`(+3).*/ 0 yield y/*->local50*/
  for x/*<-local51*/ <- (fo/*->scala::collection::immutable::List#map().*/r y/*<-local53*/ = 1; z/*<-local52*/ <- List/*->scala::package.List.*/(y/*->local53*/) yield z/*->local52*/) yield x/*->local51*/
  for x/*<-local55*/ <- List/*->scala::package.List.*/(1); y/*<-local57*/ = (for z/*<-local56*/ <- List/*->scala::package.List.*/(x/*->local55*/) yield z/*->local56*/); w/*<-local54*/ <- y/*->local57*/ yield w/*->local54*/
  for y/*<-local60*/ = (for z/*<-local59*/ <- List/*->scala::package.List.*/(1) yield z/*->local59*/); x/*<-local58*/ <- y/*->local60*/ yield x/*->local58*/

  def arrayView/*<-example::ForComprehension#arrayView().*/: Seq/*->scala::package.Seq#*/[Int/*->scala::Int#*/] = for x/*<-local61*/ <- Array/*->scala::Array.*/(1) yield x/*->local61*/

  def arrayBlock/*<-example::ForComprehension#arrayBlock().*/: Seq/*->scala::package.Seq#*/[Int/*->scala::Int#*/] = for y/*<-local63*/ = 1; x/*<-local62*/ <- Array/*->scala::Array.*/(y/*->local63*/) yield x/*->local62*/

  def checkWithImplicits/*<-example::ForComprehension#checkWithImplicits().*/(using scala.concurrent.ExecutionContext/*->scala::concurrent::ExecutionContext#*/) =
    for case Some/*->scala::Some.*/(a/*<-local65*/) <- scala.concurrent.Future/*->scala::concurrent::Future.*/(Option/*->scala::Option.*/(1)) yield a/*->local65*/

  def usingBlock/*<-example::ForComprehension#usingBlock().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/) =
    import ForComprehension/*->example::ForComprehension.*/.Box/*->example::ForComprehension.Box#*/
    for y/*<-local67*/ = 1; a/*<-local66*/ <- Box(y/*->local67*/) yield a/*->local66*/

  def unitFor/*<-example::ForComprehension#unitFor().*/(): Unit/*->scala::Unit#*/ = for y/*<-local69*/ = 1; x/*<-local68*/ <- List/*->scala::package.List.*/(y/*->local69*/) yield x/*->local68*/

  def refinedTypeArg/*<-example::ForComprehension#refinedTypeArg().*/ = for x/*<-local71*/ <- List/*->scala::package.List.*/(1) yield ForComprehension/*->example::ForComprehension.*/.mk/*->example::ForComprehension.mk().*/(x/*->local71*/)

  def refinedTypeArgParens/*<-example::ForComprehension#refinedTypeArgParens().*/ = for x/*<-local74*/ <- (Li/*->scala::collection::immutable::List#map().*/st/*->scala::package.List.*/(1)) yield ForComprehension/*->example::ForComprehension.*/.mk/*->example::ForComprehension.mk().*/(x/*->local74*/)

  def viewWithImplicits/*<-example::ForComprehension#viewWithImplicits().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/) =
    import ForComprehension/*->example::ForComprehension.*/.{Plain/*->example::ForComprehension.Plain#*/, toPlainOps/*->example::ForComprehension.toPlainOps().*/}
    for x/*<-local76*//*->local76*/ <- Plain(1); y/*<-local78*//*->local78*/ = x/*->local76*/; if y/*->local78*/ >/*->scala::Int#`>`(+3).*/ 0 yield y/*->local78*/

  def givenExtension/*<-example::ForComprehension#givenExtension().*/ =
    import ForComprehension/*->example::ForComprehension.*/.{G/*->example::ForComprehension.G#*/, given}
    for x/*<-local79*/ <- G(1)/*->example::ForComprehension.Functor#map().*/ yield x/*->local79*/

  def usingArgs/*<-example::ForComprehension#usingArgs().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/) =
    import ForComprehension/*->example::ForComprehension.*/.Box/*->example::ForComprehension.Box#*/
    for a/*<-local81*/ <- Box(1); b/*<-local80*/ <- Box(a/*->local81*/) yield a/*->local81*/ +/*->scala::Int#`+`(+4).*/ b/*->local80*/

  def extensions/*<-example::ForComprehension#extensions().*/ =
    import ForComprehension/*->example::ForComprehension.*/.{Opt/*->example::ForComprehension.Opt#*/, map/*->example::ForComprehension.map().*/, flatMap/*->example::ForComprehension.flatMap().*/}
    for a/*<-local83*/ <- Opt(1)/*->example::ForComprehension.flatMap().*/; b/*<-local82*/ <- Opt(a)/*->example::ForComprehension.map().*//*->local83*/ yield a/*->local83*/ +/*->scala::Int#`+`(+4).*/ b/*->local82*/
    for a/*<-local84*/ <- (Op/*->example::ForComprehension.map().*/t(1)) yield a/*->local84*/
    for a/*<-local85*/ <- (
 /*->example::ForComprehension.map().*/     Opt(1)
    ) yield a/*->local85*/

  def defaultArgument/*<-example::ForComprehension#defaultArgument().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/) = for x/*<-local86*/ <- ForComprehension/*->example::ForComprehension.*/.d/*->example::ForComprehension.d.*/ yield x/*->local86*/

  for case Some/*->scala::Some.*/(a/*<-local88*/) <- List/*->scala::package.List.*/(Option/*->scala::Option.*/(1)); b/*<-local89*//*->local89*/ = a/*->local88*/; if b/*->local89*/ >/*->scala::Int#`>`(+3).*/ 0 yield b/*->local89*/

  def liftedGenerator/*<-example::ForComprehension#liftedGenerator().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/) =
    import ForComprehension/*->example::ForComprehension.*/.E/*->example::ForComprehension.E.*//*->example::ForComprehension.E#*/
    for x/*<-local90*/ <- ForComprehension/*->example::ForComprehension.*/.D(1) yield x/*->local90*/
    for x/*<-local91*/ <- ForComprehension/*->example::ForComprehension.*/.D(1) if x/*->local91*/ >/*->scala::Int#`>`(+3).*/ 0 yield x/*->local91*/
    for a/*<-local93*/ <- ForComprehension/*->example::ForComprehension.*/.d/*->example::ForComprehension.d.*/; b/*<-local92*/ <- ForComprehension/*->example::ForComprehension.*/.D(a/*->local93*/) yield a/*->local93*/ +/*->scala::Int#`+`(+4).*/ b/*->local92*/
    for case Some/*->scala::Some.*/(a/*<-local95*/) <- ForComprehension/*->example::ForComprehension.*/.D(Option/*->scala::Option.*/(1)) yield a/*->local95*/
    for x/*<-local96*/ <- E(1)/*->example::ForComprehension.E.map().*/ yield x/*->local96*/

  def repeatedArgument/*<-example::ForComprehension#repeatedArgument().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/) = for x/*<-local97*/ <- ForComprehension/*->example::ForComprehension.*/.v/*->example::ForComprehension.v.*/ yield x/*->local97*/

  def liftedNested/*<-example::ForComprehension#liftedNested().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/) =
    for x/*<-local98*//*->local98*/ <- ForComprehension/*->example::ForComprehension.*/.D(1); y/*<-local100*//*->local100*/ = x/*->local98*/; if y/*->local100*/ >/*->scala::Int#`>`(+3).*/ 0 yield y/*->local100*/
    for y/*<-local102*/ = 1; x/*<-local101*/ <- ForComprehension/*->example::ForComprehension.*/.D(y/*->local102*/) yield x/*->local101*/

  def liftedUnit/*<-example::ForComprehension#liftedUnit().*/(using ForComprehension/*->example::ForComprehension.*/.Ctx/*->example::ForComprehension.Ctx#*/): Unit/*->scala::Unit#*/ = for x/*<-local103*/ <- ForComprehension/*->example::ForComprehension.*/.D(1) yield x/*->local103*/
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
    def twice/*<-example::ForComprehension.twice().*/: Opt/*->example::ForComprehension.Opt#*/[A/*->example::ForComprehension.twice().[A]*/] = map/*->example::ForComprehension.map().*/(x/*<-local104*/ => x/*->local104*/)
  }
  trait Foo/*<-example::ForComprehension.Foo#*/ { type T/*<-example::ForComprehension.Foo#T#*/ }
  def mk/*<-example::ForComprehension.mk().*/(i/*<-example::ForComprehension.mk().(i)*/: Int/*->scala::Int#*/): Foo/*->example::ForComprehension.Foo#*/ { type T/*<-local105*/ = Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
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
  given Functor/*->example::ForComprehension.Functor#*/[G] = /*<-local111*/new Functor/*->example::ForComprehension.Functor#*/[G] {
    extension [A/*<-local106*/](fa/*<-local107*/: G/*->example::ForComprehension.G#*/[A/*->local106*/]) def map/*<-local110*/[B/*<-local108*/](f/*<-local109*/: A/*->local106*/ => B/*->local108*/): G/*->example::ForComprehension.G#*/[B/*->local108*/] = G(f/*->local109*/(fa/*->local107*/.a/*->example::ForComprehension.G#a.*/))
  }
  class D/*<-example::ForComprehension.D#*/[A/*<-example::ForComprehension.D#[A]*/](val a/*<-example::ForComprehension.D#a.*//*<-example::ForComprehension.D#`<init>`().(a)*/: A/*->example::ForComprehension.D#[A]*/) {
    def map/*<-example::ForComprehension.D#map().*/[B/*<-example::ForComprehension.D#map().[B]*//*<-example::ForComprehension.D#map$default$2().[B]*/](f/*<-example::ForComprehension.D#map().(f)*/: A/*->example::ForComprehension.D#[A]*/ => B/*->example::ForComprehension.D#map().[B]*/, n/*<-example::ForComprehension.D#map().(n)*/: Int/*->scala::Int#*/ = 0)(using Ctx/*->example::ForComprehension.Ctx#*/): D/*->example::ForComprehension.D#*/[B/*->example::ForComprehension.D#map().[B]*/] = D(f/*->example::ForComprehension.D#map().(f)*/(a/*->example::ForComprehension.D#a.*/))
    def flatMap/*<-example::ForComprehension.D#flatMap().*/[B/*<-example::ForComprehension.D#flatMap().[B]*//*<-example::ForComprehension.D#flatMap$default$2().[B]*/](f/*<-example::ForComprehension.D#flatMap().(f)*/: A/*->example::ForComprehension.D#[A]*/ => D/*->example::ForComprehension.D#*/[B/*->example::ForComprehension.D#flatMap().[B]*/], n/*<-example::ForComprehension.D#flatMap().(n)*/: Int/*->scala::Int#*/ = 0)(using Ctx/*->example::ForComprehension.Ctx#*/): D/*->example::ForComprehension.D#*/[B/*->example::ForComprehension.D#flatMap().[B]*/] = f/*->example::ForComprehension.D#flatMap().(f)*/(a/*->example::ForComprehension.D#a.*/)
    def withFilter/*<-example::ForComprehension.D#withFilter().*/(p/*<-example::ForComprehension.D#withFilter().(p)*/: A/*->example::ForComprehension.D#[A]*/ => Boolean/*->scala::Boolean#*/, n/*<-example::ForComprehension.D#withFilter().(n)*/: Int/*->scala::Int#*/ = 0): D/*->example::ForComprehension.D#*/[A/*->example::ForComprehension.D#[A]*/] = this
  }
  val d/*<-example::ForComprehension.d.*/: D/*->example::ForComprehension.D#*/[Int/*->scala::Int#*/] = D(1)
  class E/*<-example::ForComprehension.E#*/[A/*<-example::ForComprehension.E#[A]*/](val a/*<-example::ForComprehension.E#a.*//*<-example::ForComprehension.E#`<init>`().(a)*/: A/*->example::ForComprehension.E#[A]*/)
  object E/*<-example::ForComprehension.E.*/ {
    extension [A/*<-example::ForComprehension.E.map().[A]*//*<-example::ForComprehension.E.map$default$3().[A]*/](e/*<-example::ForComprehension.E.map().(e)*//*<-example::ForComprehension.E.map$default$3().(e)*/: E/*->example::ForComprehension.E#*/[A/*->example::ForComprehension.E.map().[A]*//*->example::ForComprehension.E.map$default$3().[A]*/]) def map/*<-example::ForComprehension.E.map().*/[B/*<-example::ForComprehension.E.map().[B]*//*<-example::ForComprehension.E.map$default$3().[B]*/](f/*<-example::ForComprehension.E.map().(f)*/: A/*->example::ForComprehension.E.map().[A]*/ => B/*->example::ForComprehension.E.map().[B]*/, n/*<-example::ForComprehension.E.map().(n)*/: Int/*->scala::Int#*/ = 0): E/*->example::ForComprehension.E#*/[B/*->example::ForComprehension.E.map().[B]*/] = E(f/*->example::ForComprehension.E.map().(f)*/(e/*->example::ForComprehension.E.map().(e)*/.a/*->example::ForComprehension.E#a.*/))
  }
  class V/*<-example::ForComprehension.V#*/[A/*<-example::ForComprehension.V#[A]*/](val a/*<-example::ForComprehension.V#a.*//*<-example::ForComprehension.V#`<init>`().(a)*/: A/*->example::ForComprehension.V#[A]*/) {
    def map/*<-example::ForComprehension.V#map().*/[B/*<-example::ForComprehension.V#map().[B]*/](f/*<-example::ForComprehension.V#map().(f)*/: A/*->example::ForComprehension.V#[A]*/ => B/*->example::ForComprehension.V#map().[B]*/, tags/*<-example::ForComprehension.V#map().(tags)*/: String/*->scala::Predef.String#*/*)(using Ctx/*->example::ForComprehension.Ctx#*/): V/*->example::ForComprehension.V#*/[B/*->example::ForComprehension.V#map().[B]*/] = V(f/*->example::ForComprehension.V#map().(f)*/(a/*->example::ForComprehension.V#a.*/))
  }
  val v/*<-example::ForComprehension.v.*/: V/*->example::ForComprehension.V#*/[Int/*->scala::Int#*/] = V(1)
}

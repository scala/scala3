package example

import reflect.Selectable/*->scala::reflect::Selectable.*/.reflectiveSelectable/*->scala::reflect::Selectable.reflectiveSelectable().*/

object StructuralTypes/*<-example::StructuralTypes.*/:
  type User/*<-example::StructuralTypes.User#*/ = {
    def name/*<-example::StructuralTypes.User#name().*/: String/*->scala::Predef.String#*/
    def age/*<-example::StructuralTypes.User#age().*/: Int/*->scala::Int#*/
  }

  type FooUser/*<-example::StructuralTypes.FooUser#*/ = User/*->example::StructuralTypes.User#*/ {
    def foo/*<-example::StructuralTypes.FooUser#foo().*/(x/*<-example::StructuralTypes.FooUser#foo().(x)*/: Int/*->scala::Int#*/): Int/*->scala::Int#*/
  }

  val user/*<-example::StructuralTypes.user.*/ = null.asInstanceOf/*->scala::Any#asInstanceOf().*/[FooUser/*->example::StructuralTypes.FooUser#*/]
  user/*->example::StructuralTypes.user.*/.name/*->example::StructuralTypes.User#name().*/
  user/*->example::StructuralTypes.user.*/.age/*->example::StructuralTypes.User#age().*/
  val fooBar/*<-example::StructuralTypes.fooBar.*/ = user/*->example::StructuralTypes.user.*/ foo/*->example::StructuralTypes.FooUser#foo().*/ 123
  val V/*<-example::StructuralTypes.V.*/: Object/*->java::lang::Object#*/ {
    def scalameta/*<-local0*/: String/*->scala::Predef.String#*/
  } = /*<-local2*/new:
    def scalameta/*<-local1*/ = "4.0"
  V/*->example::StructuralTypes.V.*/.scalameta/*->local4*/
end StructuralTypes/*->example::StructuralTypes.*/

object StructuralTypeMembers/*<-example::StructuralTypeMembers.*/:
  def beforeVal/*<-example::StructuralTypeMembers.beforeVal().*/(x/*<-example::StructuralTypeMembers.beforeVal().(x)*/: b/*->example::StructuralTypeMembers.b.*/.A): b/*->example::StructuralTypeMembers.b.*/.A = x/*->example::StructuralTypeMembers.beforeVal().(x)*/
  val b/*<-example::StructuralTypeMembers.b.*/: { type A/*<-local5*/ } = ???/*->scala::Predef.`???`().*/
  type U/*<-example::StructuralTypeMembers.U#*/ = { type A/*<-example::StructuralTypeMembers.U#A#*/ }
  def afterAlias/*<-example::StructuralTypeMembers.afterAlias().*/(u/*<-example::StructuralTypeMembers.afterAlias().(u)*/: U/*->example::StructuralTypeMembers.U#*/): u/*->example::StructuralTypeMembers.afterAlias().(u)*/.A/*->example::StructuralTypeMembers.U#A#*/ = ???/*->scala::Predef.`???`().*/
  def beforeAlias/*<-example::StructuralTypeMembers.beforeAlias().*/(w/*<-example::StructuralTypeMembers.beforeAlias().(w)*/: W/*->example::StructuralTypeMembers.W#*/): w/*->example::StructuralTypeMembers.beforeAlias().(w)*/.A/*->example::StructuralTypeMembers.U#A#*/ = ???/*->scala::Predef.`???`().*/
  type W/*<-example::StructuralTypeMembers.W#*/ = { type A/*<-example::StructuralTypeMembers.W#A#*/ }
  type Box/*<-example::StructuralTypeMembers.Box#*/[T/*<-example::StructuralTypeMembers.Box#[T]*/] = { type A/*<-example::StructuralTypeMembers.Box#A#*/ = T/*->example::StructuralTypeMembers.Box#[T]*/ }
  def boxed/*<-example::StructuralTypeMembers.boxed().*/(b/*<-example::StructuralTypeMembers.boxed().(b)*/: Box/*->example::StructuralTypeMembers.Box#*/[Int/*->scala::Int#*/]): b/*->example::StructuralTypeMembers.boxed().(b)*/.A = ???/*->scala::Predef.`???`().*/
  def bounded/*<-example::StructuralTypeMembers.bounded().*/[T/*<-example::StructuralTypeMembers.bounded().[T]*/ <: { type A/*<-example::StructuralTypeMembers.bounded().[T]A#*/ }](t/*<-example::StructuralTypeMembers.bounded().(t)*/: T/*->example::StructuralTypeMembers.bounded().[T]*/): t/*->example::StructuralTypeMembers.bounded().(t)*/.A = ???/*->scala::Predef.`???`().*/
  def dependent/*<-example::StructuralTypeMembers.dependent().*/(x/*<-example::StructuralTypeMembers.dependent().(x)*/: { type A/*<-local6*/ }): x/*->example::StructuralTypeMembers.dependent().(x)*/.A/*->local6*/ = ???/*->scala::Predef.`???`().*/
  class BoundedClass/*<-example::StructuralTypeMembers.BoundedClass#*/[S/*<-example::StructuralTypeMembers.BoundedClass#[S]*/ <: { type A/*<-example::StructuralTypeMembers.BoundedClass#`<init>`().[S]A#*/ }](val s/*<-example::StructuralTypeMembers.BoundedClass#s.*//*<-example::StructuralTypeMembers.BoundedClass#`<init>`().(s)*/: S/*->example::StructuralTypeMembers.BoundedClass#[S]*/):
    def get/*<-example::StructuralTypeMembers.BoundedClass#get().*/: s/*->example::StructuralTypeMembers.BoundedClass#s.*/.A = ???/*->scala::Predef.`???`().*/
  trait Foo/*<-example::StructuralTypeMembers.Foo#*/:
    type A/*<-example::StructuralTypeMembers.Foo#A#*/
  def parentMember/*<-example::StructuralTypeMembers.parentMember().*/(x/*<-example::StructuralTypeMembers.parentMember().(x)*/: Foo/*->example::StructuralTypeMembers.Foo#*/ { type A/*<-local7*/ = Int/*->scala::Int#*/ }): x/*->example::StructuralTypeMembers.parentMember().(x)*/.A/*->example::StructuralTypeMembers.Foo#A#*/ = ???/*->scala::Predef.`???`().*/
  val c1/*<-example::StructuralTypeMembers.c1.*/: { type A/*<-local8*/ } = ???/*->scala::Predef.`???`().*/
  val c2/*<-example::StructuralTypeMembers.c2.*/: { type A/*<-local9*/ } = ???/*->scala::Predef.`???`().*/
  def both/*<-example::StructuralTypeMembers.both().*/(x/*<-example::StructuralTypeMembers.both().(x)*/: c1/*->example::StructuralTypeMembers.c1.*/.A/*->local9*/, y/*<-example::StructuralTypeMembers.both().(y)*/: c2/*->example::StructuralTypeMembers.c2.*/.A/*->local9*/) = ()
  def stats/*<-example::StructuralTypeMembers.stats().*/: { def count/*<-local10*/: Int/*->scala::Int#*/ } =
    val count/*<-local11*/ = 1
    ???/*->scala::Predef.`???`().*/
  def open/*<-example::StructuralTypeMembers.open().*/: { def handle/*<-local12*/: Int/*->scala::Int#*/ } =
    val res/*<-local14*/: { def handle/*<-local13*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
    res/*->local14*/

object StructuralCalls/*<-example::StructuralCalls.*/:
  class S/*<-example::StructuralCalls.S#*/:
    def s4/*<-example::StructuralCalls.S#s4().*/(a/*<-example::StructuralCalls.S#s4().(a)*/: Int/*->scala::Int#*/): { val x/*<-local15*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  val s/*<-example::StructuralCalls.s.*/ = new S/*->example::StructuralCalls.S#*/
  s/*->example::StructuralCalls.s.*/.s4/*->example::StructuralCalls.S#s4().*/(1).x
  def param/*<-example::StructuralCalls.param().*/(c/*<-example::StructuralCalls.param().(c)*/: { def close/*<-local16*/(): Unit/*->scala::Unit#*/ }) = c/*->example::StructuralCalls.param().(c)*/.close/*->local17*/()
  def lambda/*<-example::StructuralCalls.lambda().*/(xs/*<-example::StructuralCalls.lambda().(xs)*/: List/*->scala::package.List#*/[{ def close/*<-local18*/(): Unit/*->scala::Unit#*/ }]) = xs/*->example::StructuralCalls.lambda().(xs)*/.foreach/*->scala::collection::immutable::List#foreach().*/(c/*<-local20*/ => c/*->local20*/.close/*->local22*/())
  def head/*<-example::StructuralCalls.head().*/(xs/*<-example::StructuralCalls.head().(xs)*/: List/*->scala::package.List#*/[{ def close/*<-local23*/(): Unit/*->scala::Unit#*/ }]) = xs/*->example::StructuralCalls.head().(xs)*/.head/*->scala::collection::IterableOps#head().*/.close()
  val a/*<-example::StructuralCalls.a.*/: { def title/*<-local25*/: String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  val b/*<-example::StructuralCalls.b.*/ = a/*->example::StructuralCalls.a.*/
  b/*->example::StructuralCalls.b.*/.title/*->local26*/
  def size/*<-example::StructuralCalls.size().*/ = early/*->example::StructuralCalls.early.*/.size/*->local27*/
  val early/*<-example::StructuralCalls.early.*/: { def size/*<-local28*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  def cast/*<-example::StructuralCalls.cast().*/(x/*<-example::StructuralCalls.cast().(x)*/: Any/*->scala::Any#*/) = x/*->example::StructuralCalls.cast().(x)*/.asInstanceOf/*->scala::Any#asInstanceOf().*/[{ def close/*<-local29*/(): Unit/*->scala::Unit#*/ }].close()
  def bounded/*<-example::StructuralCalls.bounded().*/[T/*<-example::StructuralCalls.bounded().[T]*/ <: { def close/*<-example::StructuralCalls.bounded().[T]close().*/(): Unit/*->scala::Unit#*/ }](t/*<-example::StructuralCalls.bounded().(t)*/: T/*->example::StructuralCalls.bounded().[T]*/) = t/*->example::StructuralCalls.bounded().(t)*/.close/*->example::StructuralCalls.bounded().[T]close().*/()
  class BoundedClass/*<-example::StructuralCalls.BoundedClass#*/[S/*<-example::StructuralCalls.BoundedClass#[S]*/ <: { def close/*<-example::StructuralCalls.BoundedClass#`<init>`().[S]close().*/(): Unit/*->scala::Unit#*/ }](s/*<-example::StructuralCalls.BoundedClass#s.*//*<-example::StructuralCalls.BoundedClass#`<init>`().(s)*/: S/*->example::StructuralCalls.BoundedClass#[S]*/):
    def run/*<-example::StructuralCalls.BoundedClass#run().*/() = s/*->example::StructuralCalls.BoundedClass#s.*/.close/*->example::StructuralCalls.BoundedClass#[S]close().*/()
  def localAlias/*<-example::StructuralCalls.localAlias().*/() =
    type L/*<-local32*/ = { def m/*<-local31*/: Int/*->scala::Int#*/ }
    val l/*<-local33*/: L/*->local32*/ = ???/*->scala::Predef.`???`().*/
    l/*->local33*/.m/*->local34*/
  val n1/*<-example::StructuralCalls.n1.*/: { def label/*<-local35*/: String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  val n2/*<-example::StructuralCalls.n2.*/: { def label/*<-local36*/: String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  n1/*->example::StructuralCalls.n1.*/.label/*->local37*/
  n2/*->example::StructuralCalls.n2.*/.label/*->local38*/
  type Resource/*<-example::StructuralCalls.Resource#*/ = { type R/*<-example::StructuralCalls.Resource#R#*/; def acquire/*<-example::StructuralCalls.Resource#acquire().*/(): R/*->example::StructuralCalls.Resource#R#*/ }
  def acquire/*<-example::StructuralCalls.acquire().*/(res/*<-example::StructuralCalls.acquire().(res)*/: Resource/*->example::StructuralCalls.Resource#*/) = res/*->example::StructuralCalls.acquire().(res)*/.acquire/*->java::lang::Object#acquire().*/()
  def acquireLocal/*<-example::StructuralCalls.acquireLocal().*/(res/*<-example::StructuralCalls.acquireLocal().(res)*/: { type R/*<-local39*/; def acquire/*<-local40*/(): R/*->local39*/ }) = res/*->example::StructuralCalls.acquireLocal().(res)*/.acquire/*->java::lang::Object#acquire().*/()
  class Service/*<-example::StructuralCalls.Service#*/(val conn/*<-example::StructuralCalls.Service#conn.*//*<-example::StructuralCalls.Service#`<init>`().(conn)*/: { def close/*<-local43*/(): Unit/*->scala::Unit#*/ }):
    def stop/*<-example::StructuralCalls.Service#stop().*/() = conn/*->example::StructuralCalls.Service#conn.*/.close/*->local42*/()
  val pair/*<-example::StructuralCalls.pair.*/: ({ def a/*<-local44*/: Int/*->scala::Int#*/ }, { def a/*<-local45*/: Int/*->scala::Int#*/ }) = ???/*->scala::Predef.`???`().*/
  pair/*->example::StructuralCalls.pair.*/._1/*->scala::Tuple2#_1.*/.a
  pair/*->example::StructuralCalls.pair.*/._2/*->scala::Tuple2#_2.*/.a

object SelectableCalls/*<-example::SelectableCalls.*/:
  class Rec/*<-example::SelectableCalls.Rec#*/(elems/*<-example::SelectableCalls.Rec#elems.*//*<-example::SelectableCalls.Rec#`<init>`().(elems)*/: (String/*->scala::Predef.String#*/, Any/*->scala::Any#*/)*) extends Selectable/*->scala::Selectable#*/:
    private val fields/*<-example::SelectableCalls.Rec#fields.*/ = elems/*->example::SelectableCalls.Rec#elems.*/.toMap/*->scala::collection::IterableOnceOps#toMap().*/
    def selectDynamic/*<-example::SelectableCalls.Rec#selectDynamic().*/(name/*<-example::SelectableCalls.Rec#selectDynamic().(name)*/: String/*->scala::Predef.String#*/): Any/*->scala::Any#*/ = fields/*->example::SelectableCalls.Rec#fields.*/(name/*->example::SelectableCalls.Rec#selectDynamic().(name)*/)
    def applyDynamic/*<-example::SelectableCalls.Rec#applyDynamic().*/(name/*<-example::SelectableCalls.Rec#applyDynamic().(name)*/: String/*->scala::Predef.String#*/)(args/*<-example::SelectableCalls.Rec#applyDynamic().(args)*/: Any/*->scala::Any#*/*): Any/*->scala::Any#*/ = ???/*->scala::Predef.`???`().*/
  type Contact/*<-example::SelectableCalls.Contact#*/ = Rec/*->example::SelectableCalls.Rec#*/ { val name/*<-example::SelectableCalls.Contact#name.*/: String/*->scala::Predef.String#*/; def greet/*<-example::SelectableCalls.Contact#greet().*/(n/*<-example::SelectableCalls.Contact#greet().(n)*/: Int/*->scala::Int#*/): String/*->scala::Predef.String#*/ }
  val contact/*<-example::SelectableCalls.contact.*/ = Rec/*->example::SelectableCalls.Rec#*/("name" ->/*->scala::Predef.`->`().*/ "Emma").asInstanceOf/*->scala::Any#asInstanceOf().*/[Contact/*->example::SelectableCalls.Contact#*/]
  contact/*->example::SelectableCalls.contact.*/.name/*->example::SelectableCalls.Rec#selectDynamic().*/
  contact/*->example::SelectableCalls.contact.*/.greet/*->example::SelectableCalls.Rec#applyDynamic().*/(1)
  trait Vehicle/*<-example::SelectableCalls.Vehicle#*/ extends reflect.Selectable/*->scala::reflect::Selectable#*/:
    val wheels/*<-example::SelectableCalls.Vehicle#wheels.*/: Int/*->scala::Int#*/
  val i3/*<-example::SelectableCalls.i3.*/ = /*<-local52*/new Vehicle/*->example::SelectableCalls.Vehicle#*/:
    val wheels/*<-local48*/ = 4
    val range/*<-local49*/ = 240
    def charge/*<-local51*/(kw/*<-local50*/: Int/*->scala::Int#*/) = kw/*->local50*/
  i3/*->example::SelectableCalls.i3.*/.range/*->scala::reflect::Selectable#selectDynamic().*/
  i3/*->example::SelectableCalls.i3.*/.charge/*->scala::reflect::Selectable#applyDynamic().*/(1)

object ExtensionSelectable/*<-example::ExtensionSelectable.*/:
  class Row/*<-example::ExtensionSelectable.Row#*/ extends Selectable/*->scala::Selectable#*/
  extension (r/*<-example::ExtensionSelectable.selectDynamic().(r)*/: Row/*->example::ExtensionSelectable.Row#*/) def selectDynamic/*<-example::ExtensionSelectable.selectDynamic().*/(name/*<-example::ExtensionSelectable.selectDynamic().(name)*/: String/*->scala::Predef.String#*/): Any/*->scala::Any#*/ = ???/*->scala::Predef.`???`().*/
  type R/*<-example::ExtensionSelectable.R#*/ = Row/*->example::ExtensionSelectable.Row#*/ { val id/*<-example::ExtensionSelectable.R#id.*/: Int/*->scala::Int#*/ }
  def id/*<-example::ExtensionSelectable.id().*/(r/*<-example::ExtensionSelectable.id().(r)*/: R/*->example::ExtensionSelectable.R#*/) = r/*->example::ExtensionSelectable.id().(r)*/.id/*->example::ExtensionSelectable.selectDynamic().*/

object FieldsSelectable/*<-example::FieldsSelectable.*/:
  class FromFields/*<-example::FieldsSelectable.FromFields#*/ extends Selectable/*->scala::Selectable#*/:
    type Fields/*<-example::FieldsSelectable.FromFields#Fields#*/ = (xs: List/*->scala::package.List#*/[Int/*->scala::Int#*/])
    def selectDynamic/*<-example::FieldsSelectable.FromFields#selectDynamic().*/(key/*<-example::FieldsSelectable.FromFields#selectDynamic().(key)*/: String/*->scala::Predef.String#*/) = List/*->scala::package.List.*/(1, 2, 3)
  def test/*<-example::FieldsSelectable.test().*/(f/*<-example::FieldsSelectable.test().(f)*/: FromFields/*->example::FieldsSelectable.FromFields#*/) = f/*->example::FieldsSelectable.test().(f)*/.xs/*->example::FieldsSelectable.FromFields#selectDynamic().*/(0)

object OtherFileUses/*<-example::OtherFileUses.*/:
  def holder/*<-example::OtherFileUses.holder().*/(h/*<-example::OtherFileUses.holder().(h)*/: StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.Holder/*->example::StructuralTypesReflectiveCalls.Holder#*/): h/*->example::OtherFileUses.holder().(h)*/.A/*->local9*/ = ???/*->scala::Predef.`???`().*/
  def member/*<-example::OtherFileUses.member().*/: StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.item/*->example::StructuralTypesReflectiveCalls.item.*/.B = ???/*->scala::Predef.`???`().*/
  def call/*<-example::OtherFileUses.call().*/(s/*<-example::OtherFileUses.call().(s)*/: advanced.Structural/*->advanced::Structural#*/) = s/*->example::OtherFileUses.call().(s)*/.s1/*->advanced::Structural#s1().*/.x/*->local56*/
  def alias/*<-example::OtherFileUses.alias().*/(u/*<-example::OtherFileUses.alias().(u)*/: StructuralTypesParams/*->example::StructuralTypesParams.*/.User/*->example::StructuralTypesParams.User#*/) = u/*->example::OtherFileUses.alias().(u)*/.age/*->example::StructuralTypesParams.User#age().*/
  def person/*<-example::OtherFileUses.person().*/(p/*<-example::OtherFileUses.person().(p)*/: Person/*->example::RecOrRefined$package.Person#*/) = p/*->example::OtherFileUses.person().(p)*/.name/*->example::Record#selectDynamic().*/
  def items/*<-example::OtherFileUses.items().*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.items/*->example::StructuralTypesReflectiveCalls.items.*/.head/*->scala::collection::IterableOps#head().*/.close()
  def fetch/*<-example::OtherFileUses.fetch().*/ =
    val r/*<-local57*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.fetch/*->example::StructuralTypesReflectiveCalls.fetch().*/()
    r/*->local57*/.title/*->local58*/
  def fetchAll/*<-example::OtherFileUses.fetchAll().*/ =
    val r/*<-local59*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.fetchAll/*->example::StructuralTypesReflectiveCalls.fetchAll().*/()
    r/*->local59*/.title/*->local62*/

object InferredSelectable/*<-example::InferredSelectable.*/:
  def mk/*<-example::InferredSelectable.mk().*/(n/*<-example::InferredSelectable.mk().(n)*/: Int/*->scala::Int#*/) =
    val r/*<-local63*/ = n/*->example::InferredSelectable.mk().(n)*/ */*->scala::Int#`*`(+3).*/ 2
    /*<-local66*/new SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/:
      val wheels/*<-local64*/ = 4
      val range/*<-local65*/ = r/*->local63*/
  mk/*->example::InferredSelectable.mk().*/(1).range/*->scala::reflect::Selectable#selectDynamic().*/

object MemberParams/*<-example::MemberParams.*/:
  class Service2/*<-example::MemberParams.Service2#*/(val conn/*<-example::MemberParams.Service2#conn.*//*<-example::MemberParams.Service2#`<init>`().(conn)*/: { def send/*<-local71*/(msg/*<-local70*/: String/*->scala::Predef.String#*/): Unit/*->scala::Unit#*/ })

object OtherFileResults/*<-example::OtherFileResults.*/:
  StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.wrap/*->example::StructuralTypesReflectiveCalls.wrap().*/(1).get
  val c/*<-example::OtherFileResults.c.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.config/*->example::StructuralTypesReflectiveCalls.config().*/()
  c/*->example::OtherFileResults.c.*/.db/*->local74*/.url
  val cd/*<-example::OtherFileResults.cd.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.configDef/*->example::StructuralTypesReflectiveCalls.configDef().*/()
  val r/*<-example::OtherFileResults.r.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.find/*->example::StructuralTypesReflectiveCalls.find().*/()
  def closeables/*<-example::OtherFileResults.closeables().*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.closeables/*->example::StructuralTypesReflectiveCalls.closeables.*/.head/*->scala::collection::IterableOps#head().*/.close()
  val closeable/*<-example::OtherFileResults.closeable.*/: { def close/*<-local78*/(): Unit/*->scala::Unit#*/ } = ???/*->scala::Predef.`???`().*/
  val w/*<-example::OtherFileResults.w.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.wrap/*->example::StructuralTypesReflectiveCalls.wrap().*/(closeable/*->example::OtherFileResults.closeable.*/)
  val d/*<-example::OtherFileResults.d.*/ = c/*->example::OtherFileResults.c.*/.db/*->local80*/
  d/*->example::OtherFileResults.d.*/.url/*->local82*/

object UsingReceiver/*<-example::UsingReceiver.*/:
  class Session/*<-example::UsingReceiver.Session#*/
  given Session/*->example::UsingReceiver.Session#*/ = Session/*->example::UsingReceiver.Session#*/()
  def person/*<-example::UsingReceiver.person().*/(using s/*<-example::UsingReceiver.person().(s)*/: Session/*->example::UsingReceiver.Session#*/): Person/*->example::RecOrRefined$package.Person#*/ = ???/*->scala::Predef.`???`().*/
  person/*->example::UsingReceiver.person().*/.name/*->example::Record#selectDynamic().*/

object DerivedSignatures/*<-example::DerivedSignatures.*/:
  case class Svc/*<-example::DerivedSignatures.Svc#*/(conn/*<-example::DerivedSignatures.Svc#conn.*//*<-example::DerivedSignatures.Svc#`<init>`().(conn)*/: { def close/*<-local87*/(): Unit/*->scala::Unit#*/ })
  export StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.connect/*->example::StructuralTypesReflectiveCalls.connect().*//*<-example::DerivedSignatures.connect().*/
  case class P/*<-example::DerivedSignatures.P#*/[T/*<-example::DerivedSignatures.P#[T]*/](c/*<-example::DerivedSignatures.P#c.*//*<-example::DerivedSignatures.P#`<init>`().(c)*/: { def get/*<-local93*/: T/*->example::DerivedSignatures.P#[T]*/ })
  val p/*<-example::DerivedSignatures.p.*/: P/*->example::DerivedSignatures.P#*/[Int/*->scala::Int#*/] = ???/*->scala::Predef.`???`().*/
  p/*->example::DerivedSignatures.p.*/._1/*->example::DerivedSignatures.P#_1().*/.get/*->local95*/

object GenericCalls/*<-example::GenericCalls.*/:
  def upgrade/*<-example::GenericCalls.upgrade().*/(x/*<-example::GenericCalls.upgrade().(x)*/: { def close/*<-local96*/(): Unit/*->scala::Unit#*/ }): { def close/*<-local97*/(): Unit/*->scala::Unit#*/; def flush/*<-local98*/(): Unit/*->scala::Unit#*/ } = ???/*->scala::Predef.`???`().*/
  val xs/*<-example::GenericCalls.xs.*/: List/*->scala::package.List#*/[{ def close/*<-local99*/(): Unit/*->scala::Unit#*/ }] = ???/*->scala::Predef.`???`().*/
  xs/*->example::GenericCalls.xs.*/.map/*->scala::collection::immutable::List#map().*/(upgrade/*->example::GenericCalls.upgrade().*/).head/*->scala::collection::IterableOps#head().*/.close()
  val ys/*<-example::GenericCalls.ys.*/ = xs/*->example::GenericCalls.xs.*/.map/*->scala::collection::immutable::List#map().*/(upgrade/*->example::GenericCalls.upgrade().*/)
  def wrap/*<-example::GenericCalls.wrap().*/[T/*<-example::GenericCalls.wrap().[T]*/](v/*<-example::GenericCalls.wrap().(v)*/: T/*->example::GenericCalls.wrap().[T]*/): { def get/*<-local103*/: T/*->example::GenericCalls.wrap().[T]*/ } = ???/*->scala::Predef.`???`().*/
  val c/*<-example::GenericCalls.c.*/: { def close/*<-local104*/(): Unit/*->scala::Unit#*/ } = ???/*->scala::Predef.`???`().*/
  val ws/*<-example::GenericCalls.ws.*/ = List/*->scala::package.List.*/(wrap/*->example::GenericCalls.wrap().*/(c/*->example::GenericCalls.c.*/))

object ConversionReceiver/*<-example::ConversionReceiver.*/:
  import scala.language/*->scala::language.*/.implicitConversions/*->scala::language.implicitConversions.*/
  class Row/*<-example::ConversionReceiver.Row#*/
  given Conversion/*->scala::Conversion#*/[Row/*->example::ConversionReceiver.Row#*/, Record/*->example::Record#*/ { val id/*<-local108*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
  val row/*<-example::ConversionReceiver.row.*/: Row/*->example::ConversionReceiver.Row#*/ = ???/*->scala::Predef.`???`().*/
  row/*->example::ConversionReceiver.row.*/.id/*->example::Record#selectDynamic().*/

object NestedMembers/*<-example::NestedMembers.*/:
  val a/*<-example::NestedMembers.a.*/: { def x/*<-local110*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  val b/*<-example::NestedMembers.b.*/: { def inner/*<-local112*/: { def x/*<-local111*/: Int/*->scala::Int#*/ } } = ???/*->scala::Predef.`???`().*/
  b/*->example::NestedMembers.b.*/.inner/*->local113*/.x
  type Customer/*<-example::NestedMembers.Customer#*/ = Record/*->example::Record#*/ { val address/*<-example::NestedMembers.Customer#address.*/: Record/*->example::Record#*/ { val city/*<-local114*/: String/*->scala::Predef.String#*/ } }
  val customer/*<-example::NestedMembers.customer.*/: Customer/*->example::NestedMembers.Customer#*/ = ???/*->scala::Predef.`???`().*/
  customer/*->example::NestedMembers.customer.*/.address/*->example::Record#selectDynamic().*/.city/*->example::Record#selectDynamic().*/

object SingletonPaths/*<-example::SingletonPaths.*/:
  val a/*<-example::SingletonPaths.a.*/: { def close/*<-local115*/(): Unit/*->scala::Unit#*/ } = ???/*->scala::Predef.`???`().*/
  val b/*<-example::SingletonPaths.b.*/: a/*->example::SingletonPaths.a.*/.type = a/*->example::SingletonPaths.a.*/
  b/*->example::SingletonPaths.b.*/.close/*->java::lang::Object#close().*/()
  val t/*<-example::SingletonPaths.t.*/: { type A/*<-local117*/ <: { def m/*<-local116*/: Int/*->scala::Int#*/ } } = ???/*->scala::Predef.`???`().*/
  def f/*<-example::SingletonPaths.f().*/(x/*<-example::SingletonPaths.f().(x)*/: t/*->example::SingletonPaths.t.*/.A/*->local117*/) = x/*->example::SingletonPaths.f().(x)*/.m/*->local118*/
  val builder/*<-example::SingletonPaths.builder.*/: { def add/*<-local120*/(x/*<-local119*/: Int/*->scala::Int#*/): this.type; def build/*<-local122*/(): String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  builder/*->example::SingletonPaths.builder.*/.add/*->java::lang::Object#add().*/(1).build()

object WrittenTypes/*<-example::WrittenTypes.*/:
  val x/*<-example::WrittenTypes.x.*/: Any/*->scala::Any#*/ = ???/*->scala::Predef.`???`().*/
  val z/*<-example::WrittenTypes.z.*/ = x/*->example::WrittenTypes.x.*/.asInstanceOf/*->scala::Any#asInstanceOf().*/[{ def a/*<-local123*/: Int/*->scala::Int#*/ }]
  z/*->example::WrittenTypes.z.*/.a/*->local124*/
  (/*<-local127*/new SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/ { val wheels/*<-local125*/ = 4; val range/*<-local126*/ = 1 }).range/*->scala::reflect::Selectable#selectDynamic().*/
  (???/*->scala::Predef.`???`().*/ : { def m/*<-local129*/: Int/*->scala::Int#*/ }).m
  type Repo/*<-example::WrittenTypes.Repo#*/[T/*<-example::WrittenTypes.Repo#[T]*/] = SelectableCalls/*->example::SelectableCalls.*/.Rec/*->example::SelectableCalls.Rec#*/ { def find/*<-example::WrittenTypes.Repo#find().*/(): T/*->example::WrittenTypes.Repo#[T]*/ }
  val q/*<-example::WrittenTypes.q.*/: { def id/*<-local130*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  val repo/*<-example::WrittenTypes.repo.*/: Repo/*->example::WrittenTypes.Repo#*/[{ def id/*<-local131*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
  repo/*->example::WrittenTypes.repo.*/.find/*->example::SelectableCalls.Rec#applyDynamic().*/().id

object TypeMemberHolders/*<-example::TypeMemberHolders.*/:
  def other/*<-example::TypeMemberHolders.other().*/(x/*<-example::TypeMemberHolders.other().(x)*/: StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.t/*->example::StructuralTypesReflectiveCalls.t.*/.A/*->local117*/) = x/*->example::TypeMemberHolders.other().(x)*/.m/*->local132*/
  type U/*<-example::TypeMemberHolders.U#*/ = { type A/*<-example::TypeMemberHolders.U#A#*/ <: { def m/*<-example::TypeMemberHolders.U#A#m().*/: Int/*->scala::Int#*/ } }
  def alias/*<-example::TypeMemberHolders.alias().*/(u/*<-example::TypeMemberHolders.alias().(u)*/: U/*->example::TypeMemberHolders.U#*/)(x/*<-example::TypeMemberHolders.alias().(x)*/: u/*->example::TypeMemberHolders.alias().(u)*/.A/*->example::TypeMemberHolders.U#A#*/) = x/*->example::TypeMemberHolders.alias().(x)*/.m/*->local133*/

object MemberKinds/*<-example::MemberKinds.*/:
  val k/*<-example::MemberKinds.k.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.kinds/*->example::StructuralTypesReflectiveCalls.kinds().*/()

object MemberOverrides/*<-example::MemberOverrides.*/:
  val v/*<-example::MemberOverrides.v.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.overrides/*->example::StructuralTypesReflectiveCalls.overrides().*/()
  val f/*<-example::MemberOverrides.f.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.overridesType/*->example::StructuralTypesReflectiveCalls.overridesType().*/()
  val n/*<-example::MemberOverrides.n.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.num/*->example::StructuralTypesReflectiveCalls.num().*/()

object AnonymousMembers/*<-example::AnonymousMembers.*/:
  val a/*<-example::AnonymousMembers.a.*/ = /*<-local148*/new SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/:
    val wheels/*<-local142*/ = 4
    def m/*<-local143*/ = 1
    var x/*<-local144*/ = 1
    lazy val l/*<-local147*/ = 1

object SelfOverrides/*<-example::SelfOverrides.*/:
  val b/*<-example::SelfOverrides.b.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.box/*->example::StructuralTypesReflectiveCalls.box().*/()

object AppliedAliases/*<-example::AppliedAliases.*/:
  type Named/*<-example::AppliedAliases.Named#*/[T/*<-example::AppliedAliases.Named#[T]*/] = T/*->example::AppliedAliases.Named#[T]*/ &/*->scala::`&`#*/ { def name/*<-example::AppliedAliases.Named#name().*/: String/*->scala::Predef.String#*/ }
  type Id/*<-example::AppliedAliases.Id#*/[T/*<-example::AppliedAliases.Id#[T]*/] = T/*->example::AppliedAliases.Id#[T]*/
  val x/*<-example::AppliedAliases.x.*/: Named/*->example::AppliedAliases.Named#*/[{ def id/*<-local159*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
  x/*->example::AppliedAliases.x.*/.id
  val z/*<-example::AppliedAliases.z.*/: Id/*->example::AppliedAliases.Id#*/[{ def id/*<-local160*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
  z/*->example::AppliedAliases.z.*/.id/*->example::AppliedAliases.Id#id().*/
  type Box/*<-example::AppliedAliases.Box#*/[T/*<-example::AppliedAliases.Box#[T]*/] = { type A/*<-example::AppliedAliases.Box#A#*/ = T/*->example::AppliedAliases.Box#[T]*/ }
  val bm/*<-example::AppliedAliases.bm.*/: Box/*->example::AppliedAliases.Box#*/[{ def m/*<-local161*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
  val am/*<-example::AppliedAliases.am.*/: bm/*->example::AppliedAliases.bm.*/.A = ???/*->scala::Predef.`???`().*/
  am/*->example::AppliedAliases.am.*/.m/*->local162*/
  def local/*<-example::AppliedAliases.local().*/() =
    type L/*<-local165*/[T/*<-local163*/] = T/*->local163*/ &/*->scala::`&`#*/ { def name/*<-local164*/: String/*->scala::Predef.String#*/ }
    val lx/*<-local167*/: L/*->local165*/[{ def id/*<-local166*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
    lx/*->local167*/.id
  def localBox/*<-example::AppliedAliases.localBox().*/() =
    type LBox/*<-local170*/[T/*<-local168*/] = { type A/*<-local169*/ = T/*->local168*/ }
    val lbm/*<-local172*/: LBox/*->local170*/[{ def m/*<-local171*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
    val lam/*<-local173*/: lbm/*->local172*/.A = ???/*->scala::Predef.`???`().*/
    lam/*->local173*/.m/*->local174*/

object OpaqueAliases/*<-example::OpaqueAliases.*/:
  opaque type O/*<-example::OpaqueAliases.O#*/ = { def m/*<-example::OpaqueAliases.O#m().*/: Int/*->scala::Int#*/ }
  def use/*<-example::OpaqueAliases.use().*/(o/*<-example::OpaqueAliases.use().(o)*/: O/*->example::OpaqueAliases.O#*/) = o/*->example::OpaqueAliases.use().(o)*/.m/*->java::lang::Object#m().*/

object InsertedApplies/*<-example::InsertedApplies.*/:
  object Mk/*<-example::InsertedApplies.Mk.*/:
    def apply/*<-example::InsertedApplies.Mk.apply().*/(n/*<-example::InsertedApplies.Mk.apply().(n)*/: Int/*->scala::Int#*/) = /*<-local177*/new SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/:
      val wheels/*<-local175*/ = 4
      val range/*<-local176*/ = n/*->example::InsertedApplies.Mk.apply().(n)*/
  Mk/*->example::InsertedApplies.Mk.*/(1).range/*->scala::reflect::Selectable#selectDynamic().*/
  val people/*<-example::InsertedApplies.people.*/: List/*->scala::package.List#*/[Person/*->example::RecOrRefined$package.Person#*/] = ???/*->scala::Predef.`???`().*/
  people/*->example::InsertedApplies.people.*/(0).name/*->example::Record#selectDynamic().*/

object OperatorCalls/*<-example::OperatorCalls.*/:
  def neg/*<-example::OperatorCalls.neg().*/[T/*<-example::OperatorCalls.neg().[T]*/ <: { def unary_-/*<-example::OperatorCalls.neg().[T]`unary_-`().*/ : T/*->example::OperatorCalls.neg().[T]*/ }](t/*<-example::OperatorCalls.neg().(t)*/: T/*->example::OperatorCalls.neg().[T]*/) = -t/*->example::OperatorCalls.neg().(t)*/
  val r/*<-example::OperatorCalls.r.*/: { def +:/*<-local181*/(x/*<-local180*/: Int/*->scala::Int#*/): Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  1 +: r/*->example::OperatorCalls.r.*/

object LocalClasses/*<-example::LocalClasses.*/:
  def run/*<-example::LocalClasses.run().*/() =
    class Svc/*<-local186*/(val conn/*<-local182*/: { def close(): Unit }):
      def stop/*<-local185*/() = conn/*->local182*/.close/*->local184*/()
    class Pool/*<-local193*/[R/*<-local188*/ <: { def close(): Unit }](r/*<-local190*/: R/*->local188*/):
      def drain/*<-local192*/() = r/*->local190*/.close/*->local191*/()
    ()

object PolyExtensionSelectable/*<-example::PolyExtensionSelectable.*/:
  class Row/*<-example::PolyExtensionSelectable.Row#*/ extends Selectable/*->scala::Selectable#*/
  extension (r/*<-example::PolyExtensionSelectable.selectDynamic().(r)*/: Row/*->example::PolyExtensionSelectable.Row#*/) def selectDynamic/*<-example::PolyExtensionSelectable.selectDynamic().*/[T/*<-example::PolyExtensionSelectable.selectDynamic().[T]*/](name/*<-example::PolyExtensionSelectable.selectDynamic().(name)*/: String/*->scala::Predef.String#*/): T/*->example::PolyExtensionSelectable.selectDynamic().[T]*/ = ???/*->scala::Predef.`???`().*/
  type R/*<-example::PolyExtensionSelectable.R#*/ = Row/*->example::PolyExtensionSelectable.Row#*/ { val id/*<-example::PolyExtensionSelectable.R#id.*/: Int/*->scala::Int#*/ }
  def id/*<-example::PolyExtensionSelectable.id().*/(r/*<-example::PolyExtensionSelectable.id().(r)*/: R/*->example::PolyExtensionSelectable.R#*/) = r/*->example::PolyExtensionSelectable.id().(r)*/.id/*->example::PolyExtensionSelectable.selectDynamic().*/

object VarAssignments/*<-example::VarAssignments.*/:
  val k/*<-example::VarAssignments.k.*/: { var w/*<-local195*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  k/*->example::VarAssignments.k.*/.w = 1
  val j/*<-example::VarAssignments.j.*/ = k/*->example::VarAssignments.k.*/
  j/*->example::VarAssignments.j.*/.w = 2

object ExplicitCalls/*<-example::ExplicitCalls.*/:
  val x/*<-example::ExplicitCalls.x.*/: { val w/*<-local198*/: Int/*->scala::Int#*/; def m/*<-local200*/(i/*<-local199*/: Int/*->scala::Int#*/): Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  x/*->example::ExplicitCalls.x.*/.selectDynamic/*->local201*/("w")
  x/*->example::ExplicitCalls.x.*/.applyDynamic/*->local202*/("m", classOf[Int])(1)
  val r/*<-example::ExplicitCalls.r.*/: SelectableCalls/*->example::SelectableCalls.*/.Rec/*->example::SelectableCalls.Rec#*/ { var w/*<-local203*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  r/*->example::ExplicitCalls.r.*/.w/*->example::SelectableCalls.Rec#applyDynamic().*/ = 1

object InsertedNames/*<-example::InsertedNames.*/:
  val f/*<-example::InsertedNames.f.*/: { def apply/*<-local207*/(x/*<-local206*/: Int/*->scala::Int#*/): Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  f/*->example::InsertedNames.f.*//*->local208*/(1)
  val u/*<-example::InsertedNames.u.*/: { def update/*<-local211*/(i/*<-local209*/: Int/*->scala::Int#*/, v/*<-local210*/: Int/*->scala::Int#*/): Unit/*->scala::Unit#*/ } = ???/*->scala::Predef.`???`().*/
  u/*->example::InsertedNames.u.*//*->local212*/(0) = 1
  val m/*<-example::InsertedNames.m.*/: { def map/*<-local214*/(g/*<-local213*/: Int/*->scala::Int#*/ => Int/*->scala::Int#*/): Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  for x/*<-local216*/ <- m/*->example::InsertedNames.m.*//*->local215*/ yield x/*->local216*/
  val rec/*<-example::InsertedNames.rec.*/: SelectableCalls/*->example::SelectableCalls.*/.Rec/*->example::SelectableCalls.Rec#*/ { def apply/*<-local218*/(x/*<-local217*/: Int/*->scala::Int#*/): Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  rec/*->example::InsertedNames.rec.*/(1)

object BackquotedCalls/*<-example::BackquotedCalls.*/:
  val b/*<-example::BackquotedCalls.b.*/: { def `a b`/*<-local219*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  b/*->example::BackquotedCalls.b.*/.`a b`

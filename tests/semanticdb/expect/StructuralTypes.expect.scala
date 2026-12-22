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
  V/*->example::StructuralTypes.V.*/.scalameta/*->local0*/
end StructuralTypes/*->example::StructuralTypes.*/

object StructuralTypeMembers/*<-example::StructuralTypeMembers.*/:
  def beforeVal/*<-example::StructuralTypeMembers.beforeVal().*/(x/*<-example::StructuralTypeMembers.beforeVal().(x)*/: b/*->example::StructuralTypeMembers.b.*/.A/*->local4*/): b/*->example::StructuralTypeMembers.b.*/.A/*->local4*/ = x/*->example::StructuralTypeMembers.beforeVal().(x)*/
  val b/*<-example::StructuralTypeMembers.b.*/: { type A/*<-local4*/ } = ???/*->scala::Predef.`???`().*/
  type U/*<-example::StructuralTypeMembers.U#*/ = { type A/*<-example::StructuralTypeMembers.U#A#*/ }
  def afterAlias/*<-example::StructuralTypeMembers.afterAlias().*/(u/*<-example::StructuralTypeMembers.afterAlias().(u)*/: U/*->example::StructuralTypeMembers.U#*/): u/*->example::StructuralTypeMembers.afterAlias().(u)*/.A/*->example::StructuralTypeMembers.U#A#*/ = ???/*->scala::Predef.`???`().*/
  def beforeAlias/*<-example::StructuralTypeMembers.beforeAlias().*/(w/*<-example::StructuralTypeMembers.beforeAlias().(w)*/: W/*->example::StructuralTypeMembers.W#*/): w/*->example::StructuralTypeMembers.beforeAlias().(w)*/.A/*->example::StructuralTypeMembers.W#A#*/ = ???/*->scala::Predef.`???`().*/
  type W/*<-example::StructuralTypeMembers.W#*/ = { type A/*<-example::StructuralTypeMembers.W#A#*/ }
  type Box/*<-example::StructuralTypeMembers.Box#*/[T/*<-example::StructuralTypeMembers.Box#[T]*/] = { type A/*<-example::StructuralTypeMembers.Box#A#*/ = T/*->example::StructuralTypeMembers.Box#[T]*/ }
  def boxed/*<-example::StructuralTypeMembers.boxed().*/(b/*<-example::StructuralTypeMembers.boxed().(b)*/: Box/*->example::StructuralTypeMembers.Box#*/[Int/*->scala::Int#*/]): b/*->example::StructuralTypeMembers.boxed().(b)*/.A/*->example::StructuralTypeMembers.Box#A#*/ = ???/*->scala::Predef.`???`().*/
  def bounded/*<-example::StructuralTypeMembers.bounded().*/[T/*<-example::StructuralTypeMembers.bounded().[T]*/ <: { type A/*<-example::StructuralTypeMembers.bounded().[T]A#*/ }](t/*<-example::StructuralTypeMembers.bounded().(t)*/: T/*->example::StructuralTypeMembers.bounded().[T]*/): t/*->example::StructuralTypeMembers.bounded().(t)*/.A/*->example::StructuralTypeMembers.bounded().[T]A#*/ = ???/*->scala::Predef.`???`().*/
  def dependent/*<-example::StructuralTypeMembers.dependent().*/(x/*<-example::StructuralTypeMembers.dependent().(x)*/: { type A/*<-local5*/ }): x/*->example::StructuralTypeMembers.dependent().(x)*/.A/*->local5*/ = ???/*->scala::Predef.`???`().*/
  class BoundedClass/*<-example::StructuralTypeMembers.BoundedClass#*/[S/*<-example::StructuralTypeMembers.BoundedClass#[S]*/ <: { type A/*<-example::StructuralTypeMembers.BoundedClass#`<init>`().[S]A#*/ }](val s/*<-example::StructuralTypeMembers.BoundedClass#s.*//*<-example::StructuralTypeMembers.BoundedClass#`<init>`().(s)*/: S/*->example::StructuralTypeMembers.BoundedClass#[S]*/):
    def get/*<-example::StructuralTypeMembers.BoundedClass#get().*/: s/*->example::StructuralTypeMembers.BoundedClass#s.*/.A/*->example::StructuralTypeMembers.BoundedClass#`<init>`().[S]A#*/ = ???/*->scala::Predef.`???`().*/
  trait Foo/*<-example::StructuralTypeMembers.Foo#*/:
    type A/*<-example::StructuralTypeMembers.Foo#A#*/
  def parentMember/*<-example::StructuralTypeMembers.parentMember().*/(x/*<-example::StructuralTypeMembers.parentMember().(x)*/: Foo/*->example::StructuralTypeMembers.Foo#*/ { type A/*<-local6*/ = Int/*->scala::Int#*/ }): x/*->example::StructuralTypeMembers.parentMember().(x)*/.A/*->example::StructuralTypeMembers.Foo#A#*/ = ???/*->scala::Predef.`???`().*/
  val c1/*<-example::StructuralTypeMembers.c1.*/: { type A/*<-local7*/ } = ???/*->scala::Predef.`???`().*/
  val c2/*<-example::StructuralTypeMembers.c2.*/: { type A/*<-local8*/ } = ???/*->scala::Predef.`???`().*/
  def both/*<-example::StructuralTypeMembers.both().*/(x/*<-example::StructuralTypeMembers.both().(x)*/: c1/*->example::StructuralTypeMembers.c1.*/.A/*->local7*/, y/*<-example::StructuralTypeMembers.both().(y)*/: c2/*->example::StructuralTypeMembers.c2.*/.A/*->local8*/) = ()
  def stats/*<-example::StructuralTypeMembers.stats().*/: { def count/*<-local9*/: Int/*->scala::Int#*/ } =
    val count/*<-local10*/ = 1
    ???/*->scala::Predef.`???`().*/
  def open/*<-example::StructuralTypeMembers.open().*/: { def handle/*<-local11*/: Int/*->scala::Int#*/ } =
    val res/*<-local13*/: { def handle/*<-local12*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
    res/*->local13*/

object StructuralCalls/*<-example::StructuralCalls.*/:
  class S/*<-example::StructuralCalls.S#*/:
    def s4/*<-example::StructuralCalls.S#s4().*/(a/*<-example::StructuralCalls.S#s4().(a)*/: Int/*->scala::Int#*/): { val x/*<-local14*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  val s/*<-example::StructuralCalls.s.*/ = new S/*->example::StructuralCalls.S#*/
  s/*->example::StructuralCalls.s.*/.s4/*->example::StructuralCalls.S#s4().*/(1).x/*->local14*/
  def param/*<-example::StructuralCalls.param().*/(c/*<-example::StructuralCalls.param().(c)*/: { def close/*<-local15*/(): Unit/*->scala::Unit#*/ }) = c/*->example::StructuralCalls.param().(c)*/.close/*->local15*/()
  def lambda/*<-example::StructuralCalls.lambda().*/(xs/*<-example::StructuralCalls.lambda().(xs)*/: List/*->scala::package.List#*/[{ def close/*<-local16*/(): Unit/*->scala::Unit#*/ }]) = xs/*->example::StructuralCalls.lambda().(xs)*/.foreach/*->scala::collection::immutable::List#foreach().*/(c/*<-local17*/ => c/*->local17*/.close())
  def head/*<-example::StructuralCalls.head().*/(xs/*<-example::StructuralCalls.head().(xs)*/: List/*->scala::package.List#*/[{ def close/*<-local19*/(): Unit/*->scala::Unit#*/ }]) = xs/*->example::StructuralCalls.head().(xs)*/.head/*->scala::collection::IterableOps#head().*/.close()
  val a/*<-example::StructuralCalls.a.*/: { def title/*<-local20*/: String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  val b/*<-example::StructuralCalls.b.*/ = a/*->example::StructuralCalls.a.*/
  b/*->example::StructuralCalls.b.*/.title
  def size/*<-example::StructuralCalls.size().*/ = early/*->example::StructuralCalls.early.*/.size/*->local21*/
  val early/*<-example::StructuralCalls.early.*/: { def size/*<-local21*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  def cast/*<-example::StructuralCalls.cast().*/(x/*<-example::StructuralCalls.cast().(x)*/: Any/*->scala::Any#*/) = x/*->example::StructuralCalls.cast().(x)*/.asInstanceOf/*->scala::Any#asInstanceOf().*/[{ def close/*<-local22*/(): Unit/*->scala::Unit#*/ }].close()
  def bounded/*<-example::StructuralCalls.bounded().*/[T/*<-example::StructuralCalls.bounded().[T]*/ <: { def close/*<-example::StructuralCalls.bounded().[T]close().*/(): Unit/*->scala::Unit#*/ }](t/*<-example::StructuralCalls.bounded().(t)*/: T/*->example::StructuralCalls.bounded().[T]*/) = t/*->example::StructuralCalls.bounded().(t)*/.close/*->example::StructuralCalls.bounded().[T]close().*/()
  class BoundedClass/*<-example::StructuralCalls.BoundedClass#*/[S/*<-example::StructuralCalls.BoundedClass#[S]*/ <: { def close/*<-example::StructuralCalls.BoundedClass#`<init>`().[S]close().*/(): Unit/*->scala::Unit#*/ }](s/*<-example::StructuralCalls.BoundedClass#s.*//*<-example::StructuralCalls.BoundedClass#`<init>`().(s)*/: S/*->example::StructuralCalls.BoundedClass#[S]*/):
    def run/*<-example::StructuralCalls.BoundedClass#run().*/() = s/*->example::StructuralCalls.BoundedClass#s.*/.close/*->example::StructuralCalls.BoundedClass#`<init>`().[S]close().*/()
  def localAlias/*<-example::StructuralCalls.localAlias().*/() =
    type L/*<-local24*/ = { def m/*<-local23*/: Int/*->scala::Int#*/ }
    val l/*<-local25*/: L/*->local24*/ = ???/*->scala::Predef.`???`().*/
    l/*->local25*/.m/*->local23*/
  val n1/*<-example::StructuralCalls.n1.*/: { def label/*<-local26*/: String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  val n2/*<-example::StructuralCalls.n2.*/: { def label/*<-local27*/: String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  n1/*->example::StructuralCalls.n1.*/.label/*->local26*/
  n2/*->example::StructuralCalls.n2.*/.label/*->local27*/
  type Resource/*<-example::StructuralCalls.Resource#*/ = { type R/*<-example::StructuralCalls.Resource#R#*/; def acquire/*<-example::StructuralCalls.Resource#acquire().*/(): R/*->example::StructuralCalls.Resource#R#*/ }
  def acquire/*<-example::StructuralCalls.acquire().*/(res/*<-example::StructuralCalls.acquire().(res)*/: Resource/*->example::StructuralCalls.Resource#*/) = res/*->example::StructuralCalls.acquire().(res)*/.acquire/*->example::StructuralCalls.Resource#acquire().*/()
  def acquireLocal/*<-example::StructuralCalls.acquireLocal().*/(res/*<-example::StructuralCalls.acquireLocal().(res)*/: { type R/*<-local28*/; def acquire/*<-local29*/(): R/*->local28*/ }) = res/*->example::StructuralCalls.acquireLocal().(res)*/.acquire/*->local29*/()
  class Service/*<-example::StructuralCalls.Service#*/(val conn/*<-example::StructuralCalls.Service#conn.*//*<-example::StructuralCalls.Service#`<init>`().(conn)*/: { def close/*<-local30*/(): Unit/*->scala::Unit#*/ }):
    def stop/*<-example::StructuralCalls.Service#stop().*/() = conn/*->example::StructuralCalls.Service#conn.*/.close/*->local30*/()
  val pair/*<-example::StructuralCalls.pair.*/: ({ def a/*<-local31*/: Int/*->scala::Int#*/ }, { def a/*<-local32*/: Int/*->scala::Int#*/ }) = ???/*->scala::Predef.`???`().*/
  pair/*->example::StructuralCalls.pair.*/._1/*->scala::Tuple2#_1.*/.a
  pair/*->example::StructuralCalls.pair.*/._2/*->scala::Tuple2#_2.*/.a
  val pair2/*<-example::StructuralCalls.pair2.*/: ({ def a/*<-local33*/: Int/*->scala::Int#*/ }, { def a/*<-local34*/: String/*->scala::Predef.String#*/ }) = ???/*->scala::Predef.`???`().*/
  pair2/*->example::StructuralCalls.pair2.*/._1/*->scala::Tuple2#_1.*/.a
  pair2/*->example::StructuralCalls.pair2.*/._2/*->scala::Tuple2#_2.*/.a
  val pair3/*<-example::StructuralCalls.pair3.*/: ({ val a/*<-local35*/: Int/*->scala::Int#*/ }, { val a/*<-local36*/: String/*->scala::Predef.String#*/ }) = ???/*->scala::Predef.`???`().*/
  val pair4/*<-example::StructuralCalls.pair4.*/: ({ def a/*<-local37*/: this.type }, { def a/*<-local39*/: Int/*->scala::Int#*/ }) = ???/*->scala::Predef.`???`().*/
  val pair5/*<-example::StructuralCalls.pair5.*/: ([T] => T => T, [T] => T => Int) = ???/*->scala::Predef.`???`().*/
  def pairOf/*<-example::StructuralCalls.pairOf().*/(i/*<-example::StructuralCalls.pairOf().(i)*/: Int/*->scala::Int#*/): ({ def a/*<-local44*/: Int/*->scala::Int#*/ }, { def a/*<-local45*/: String/*->scala::Predef.String#*/ }) = ???/*->scala::Predef.`???`().*/
  type Pair2/*<-example::StructuralCalls.Pair2#*/ = ({ def a/*<-example::StructuralCalls.Pair2#a().*/: Int/*->scala::Int#*/ }, { def a/*<-example::StructuralCalls.Pair2#a().*/: String/*->scala::Predef.String#*/ })
  def pairOfT/*<-example::StructuralCalls.pairOfT().*/[T/*<-example::StructuralCalls.pairOfT().[T]*/](t/*<-example::StructuralCalls.pairOfT().(t)*/: T/*->example::StructuralCalls.pairOfT().[T]*/): ({ def a/*<-local46*/: T/*->example::StructuralCalls.pairOfT().[T]*/ }, { def a/*<-local47*/: List/*->scala::package.List#*/[T/*->example::StructuralCalls.pairOfT().[T]*/] }) = ???/*->scala::Predef.`???`().*/
  case class PairBox/*<-example::StructuralCalls.PairBox#*/[T/*<-example::StructuralCalls.PairBox#[T]*/](c/*<-example::StructuralCalls.PairBox#c.*//*<-example::StructuralCalls.PairBox#`<init>`().(c)*/: ({ def a/*<-local48*/: T/*->example::StructuralCalls.PairBox#[T]*/ }, { def a/*<-local49*/: List/*->scala::package.List#*/[T/*->example::StructuralCalls.PairBox#[T]*/] }))
  def pairOfX/*<-example::StructuralCalls.pairOfX().*/(x/*<-example::StructuralCalls.pairOfX().(x)*/: AnyRef/*->scala::AnyRef#*/): ({ def a/*<-local54*/: x/*->example::StructuralCalls.pairOfX().(x)*/.type }, { def a/*<-local55*/: Int/*->scala::Int#*/ }) = ???/*->scala::Predef.`???`().*/
  def pairOfId/*<-example::StructuralCalls.pairOfId().*/[T/*<-example::StructuralCalls.pairOfId().[T]*/](t/*<-example::StructuralCalls.pairOfId().(t)*/: T/*->example::StructuralCalls.pairOfId().[T]*/): ({ def id/*<-local56*/: Int/*->scala::Int#*/; def a/*<-local57*/: T/*->example::StructuralCalls.pairOfId().[T]*/ }, { def id/*<-local58*/: Int/*->scala::Int#*/; def a/*<-local59*/: List/*->scala::package.List#*/[T/*->example::StructuralCalls.pairOfId().[T]*/] }) = ???/*->scala::Predef.`???`().*/
  type PairId/*<-example::StructuralCalls.PairId#*/[T/*<-example::StructuralCalls.PairId#[T]*/] = ({ def id/*<-example::StructuralCalls.PairId#id().*/: Int/*->scala::Int#*/; def a/*<-example::StructuralCalls.PairId#a().*/: T/*->example::StructuralCalls.PairId#[T]*/ }, { def id/*<-example::StructuralCalls.PairId#id().*/: Int/*->scala::Int#*/; def a/*<-example::StructuralCalls.PairId#a().*/: List/*->scala::package.List#*/[T/*->example::StructuralCalls.PairId#[T]*/] })
  trait HolderA/*<-example::StructuralCalls.HolderA#*/ { type A/*<-example::StructuralCalls.HolderA#A#*/ }
  def pairOfXA/*<-example::StructuralCalls.pairOfXA().*/(h/*<-example::StructuralCalls.pairOfXA().(h)*/: HolderA/*->example::StructuralCalls.HolderA#*/): ({ def a/*<-local60*/: h/*->example::StructuralCalls.pairOfXA().(h)*/.A/*->example::StructuralCalls.HolderA#A#*/ }, { def a/*<-local61*/: Int/*->scala::Int#*/ }) = ???/*->scala::Predef.`???`().*/
  val i3t/*<-example::StructuralCalls.i3t.*/: SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/ { val range/*<-local62*/: Int/*->scala::Int#*/ } = /*<-local65*/new SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/:
    val wheels/*<-local63*/ = 4
    val range/*<-local64*/ = 240
  i3t/*->example::StructuralCalls.i3t.*/.range/*->local62*/

object SelectableCalls/*<-example::SelectableCalls.*/:
  class Rec/*<-example::SelectableCalls.Rec#*/(elems/*<-example::SelectableCalls.Rec#elems.*//*<-example::SelectableCalls.Rec#`<init>`().(elems)*/: (String/*->scala::Predef.String#*/, Any/*->scala::Any#*/)*) extends Selectable/*->scala::Selectable#*/:
    private val fields/*<-example::SelectableCalls.Rec#fields.*/ = elems/*->example::SelectableCalls.Rec#elems.*/.toMap/*->scala::collection::IterableOnceOps#toMap().*/
    def selectDynamic/*<-example::SelectableCalls.Rec#selectDynamic().*/(name/*<-example::SelectableCalls.Rec#selectDynamic().(name)*/: String/*->scala::Predef.String#*/): Any/*->scala::Any#*/ = fields/*->example::SelectableCalls.Rec#fields.*/(name/*->example::SelectableCalls.Rec#selectDynamic().(name)*/)
    def applyDynamic/*<-example::SelectableCalls.Rec#applyDynamic().*/(name/*<-example::SelectableCalls.Rec#applyDynamic().(name)*/: String/*->scala::Predef.String#*/)(args/*<-example::SelectableCalls.Rec#applyDynamic().(args)*/: Any/*->scala::Any#*/*): Any/*->scala::Any#*/ = ???/*->scala::Predef.`???`().*/
  type Contact/*<-example::SelectableCalls.Contact#*/ = Rec/*->example::SelectableCalls.Rec#*/ { val name/*<-example::SelectableCalls.Contact#name.*/: String/*->scala::Predef.String#*/; def greet/*<-example::SelectableCalls.Contact#greet().*/(n/*<-example::SelectableCalls.Contact#greet().(n)*/: Int/*->scala::Int#*/): String/*->scala::Predef.String#*/ }
  val contact/*<-example::SelectableCalls.contact.*/ = Rec/*->example::SelectableCalls.Rec#*/("name" ->/*->scala::Predef.`->`().*/ "Emma").asInstanceOf/*->scala::Any#asInstanceOf().*/[Contact/*->example::SelectableCalls.Contact#*/]
  contact/*->example::SelectableCalls.contact.*/.name/*->example::SelectableCalls.Contact#name.*/
  contact/*->example::SelectableCalls.contact.*/.greet/*->example::SelectableCalls.Contact#greet().*/(1)
  trait Vehicle/*<-example::SelectableCalls.Vehicle#*/ extends reflect.Selectable/*->scala::reflect::Selectable#*/:
    val wheels/*<-example::SelectableCalls.Vehicle#wheels.*/: Int/*->scala::Int#*/
  val i3/*<-example::SelectableCalls.i3.*/ = /*<-local71*/new Vehicle/*->example::SelectableCalls.Vehicle#*/:
    val wheels/*<-local67*/ = 4
    val range/*<-local68*/ = 240
    def charge/*<-local70*/(kw/*<-local69*/: Int/*->scala::Int#*/) = kw/*->local69*/
  i3/*->example::SelectableCalls.i3.*/.range/*->local68*/
  i3/*->example::SelectableCalls.i3.*/.charge/*->local70*/(1)

object ExtensionSelectable/*<-example::ExtensionSelectable.*/:
  class Row/*<-example::ExtensionSelectable.Row#*/ extends Selectable/*->scala::Selectable#*/
  extension (r/*<-example::ExtensionSelectable.selectDynamic().(r)*/: Row/*->example::ExtensionSelectable.Row#*/) def selectDynamic/*<-example::ExtensionSelectable.selectDynamic().*/(name/*<-example::ExtensionSelectable.selectDynamic().(name)*/: String/*->scala::Predef.String#*/): Any/*->scala::Any#*/ = ???/*->scala::Predef.`???`().*/
  type R/*<-example::ExtensionSelectable.R#*/ = Row/*->example::ExtensionSelectable.Row#*/ { val id/*<-example::ExtensionSelectable.R#id.*/: Int/*->scala::Int#*/ }
  def id/*<-example::ExtensionSelectable.id().*/(r/*<-example::ExtensionSelectable.id().(r)*/: R/*->example::ExtensionSelectable.R#*/) = r/*->example::ExtensionSelectable.id().(r)*/.id/*->example::ExtensionSelectable.R#id.*/

object FieldsSelectable/*<-example::FieldsSelectable.*/:
  class FromFields/*<-example::FieldsSelectable.FromFields#*/ extends Selectable/*->scala::Selectable#*/:
    type Fields/*<-example::FieldsSelectable.FromFields#Fields#*/ = (xs: List/*->scala::package.List#*/[Int/*->scala::Int#*/])
    def selectDynamic/*<-example::FieldsSelectable.FromFields#selectDynamic().*/(key/*<-example::FieldsSelectable.FromFields#selectDynamic().(key)*/: String/*->scala::Predef.String#*/) = List/*->scala::package.List.*/(1, 2, 3)
  def test/*<-example::FieldsSelectable.test().*/(f/*<-example::FieldsSelectable.test().(f)*/: FromFields/*->example::FieldsSelectable.FromFields#*/) = f/*->example::FieldsSelectable.test().(f)*/.xs/*->example::FieldsSelectable.FromFields#selectDynamic().*/(0)

object OtherFileUses/*<-example::OtherFileUses.*/:
  def holder/*<-example::OtherFileUses.holder().*/(h/*<-example::OtherFileUses.holder().(h)*/: StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.Holder/*->example::StructuralTypesReflectiveCalls.Holder#*/): h/*->example::OtherFileUses.holder().(h)*/.A/*->example::StructuralTypesReflectiveCalls.Holder#A#*/ = ???/*->scala::Predef.`???`().*/
  def member/*<-example::OtherFileUses.member().*/: StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.item/*->example::StructuralTypesReflectiveCalls.item.*/.B = ???/*->scala::Predef.`???`().*/
  def call/*<-example::OtherFileUses.call().*/(s/*<-example::OtherFileUses.call().(s)*/: advanced.Structural/*->advanced::Structural#*/) = s/*->example::OtherFileUses.call().(s)*/.s1/*->advanced::Structural#s1().*/.x
  def alias/*<-example::OtherFileUses.alias().*/(u/*<-example::OtherFileUses.alias().(u)*/: StructuralTypesParams/*->example::StructuralTypesParams.*/.User/*->example::StructuralTypesParams.User#*/) = u/*->example::OtherFileUses.alias().(u)*/.age/*->example::StructuralTypesParams.User#age().*/
  def person/*<-example::OtherFileUses.person().*/(p/*<-example::OtherFileUses.person().(p)*/: Person/*->example::RecOrRefined$package.Person#*/) = p/*->example::OtherFileUses.person().(p)*/.name/*->example::RecOrRefined$package.Person#name.*/
  def items/*<-example::OtherFileUses.items().*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.items/*->example::StructuralTypesReflectiveCalls.items.*/.head/*->scala::collection::IterableOps#head().*/.close()
  def fetch/*<-example::OtherFileUses.fetch().*/ =
    val r/*<-local73*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.fetch/*->example::StructuralTypesReflectiveCalls.fetch().*/()
    r/*->local73*/.title
  def fetchAll/*<-example::OtherFileUses.fetchAll().*/ =
    val r/*<-local74*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.fetchAll/*->example::StructuralTypesReflectiveCalls.fetchAll().*/()
    r/*->local74*/.title

object InferredSelectable/*<-example::InferredSelectable.*/:
  def mk/*<-example::InferredSelectable.mk().*/(n/*<-example::InferredSelectable.mk().(n)*/: Int/*->scala::Int#*/) =
    val r/*<-local77*/ = n/*->example::InferredSelectable.mk().(n)*/ */*->scala::Int#`*`(+3).*/ 2
    /*<-local80*/new SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/:
      val wheels/*<-local78*/ = 4
      val range/*<-local79*/ = r/*->local77*/
  mk/*->example::InferredSelectable.mk().*/(1).range/*->local79*/

object MemberParams/*<-example::MemberParams.*/:
  class Service2/*<-example::MemberParams.Service2#*/(val conn/*<-example::MemberParams.Service2#conn.*//*<-example::MemberParams.Service2#`<init>`().(conn)*/: { def send/*<-local82*/(msg/*<-local83*/: String/*->scala::Predef.String#*/): Unit/*->scala::Unit#*/ })

object OtherFileResults/*<-example::OtherFileResults.*/:
  StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.wrap/*->example::StructuralTypesReflectiveCalls.wrap().*/(1).get
  val c/*<-example::OtherFileResults.c.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.config/*->example::StructuralTypesReflectiveCalls.config().*/()
  c/*->example::OtherFileResults.c.*/.db.url
  val cd/*<-example::OtherFileResults.cd.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.configDef/*->example::StructuralTypesReflectiveCalls.configDef().*/()
  val r/*<-example::OtherFileResults.r.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.find/*->example::StructuralTypesReflectiveCalls.find().*/()
  def closeables/*<-example::OtherFileResults.closeables().*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.closeables/*->example::StructuralTypesReflectiveCalls.closeables.*/.head/*->scala::collection::IterableOps#head().*/.close()
  val closeable/*<-example::OtherFileResults.closeable.*/: { def close/*<-local89*/(): Unit/*->scala::Unit#*/ } = ???/*->scala::Predef.`???`().*/
  val w/*<-example::OtherFileResults.w.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.wrap/*->example::StructuralTypesReflectiveCalls.wrap().*/(closeable/*->example::OtherFileResults.closeable.*/)
  val d/*<-example::OtherFileResults.d.*/ = c/*->example::OtherFileResults.c.*/.db
  d/*->example::OtherFileResults.d.*/.url

object UsingReceiver/*<-example::UsingReceiver.*/:
  class Session/*<-example::UsingReceiver.Session#*/
  given Session/*->example::UsingReceiver.Session#*/ = Session/*->example::UsingReceiver.Session#*/()
  def person/*<-example::UsingReceiver.person().*/(using s/*<-example::UsingReceiver.person().(s)*/: Session/*->example::UsingReceiver.Session#*/): Person/*->example::RecOrRefined$package.Person#*/ = ???/*->scala::Predef.`???`().*/
  person/*->example::UsingReceiver.person().*/.name/*->example::RecOrRefined$package.Person#name.*/

object DerivedSignatures/*<-example::DerivedSignatures.*/:
  case class Svc/*<-example::DerivedSignatures.Svc#*/(conn/*<-example::DerivedSignatures.Svc#conn.*//*<-example::DerivedSignatures.Svc#`<init>`().(conn)*/: { def close/*<-local92*/(): Unit/*->scala::Unit#*/ })
  export StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.connect/*->example::StructuralTypesReflectiveCalls.connect().*//*<-example::DerivedSignatures.connect().*/
  case class P/*<-example::DerivedSignatures.P#*/[T/*<-example::DerivedSignatures.P#[T]*/](c/*<-example::DerivedSignatures.P#c.*//*<-example::DerivedSignatures.P#`<init>`().(c)*/: { def get/*<-local94*/: T/*->example::DerivedSignatures.P#[T]*/ })
  val p/*<-example::DerivedSignatures.p.*/: P/*->example::DerivedSignatures.P#*/[Int/*->scala::Int#*/] = ???/*->scala::Predef.`???`().*/
  p/*->example::DerivedSignatures.p.*/._1/*->example::DerivedSignatures.P#_1().*/.get

object GenericCalls/*<-example::GenericCalls.*/:
  def upgrade/*<-example::GenericCalls.upgrade().*/(x/*<-example::GenericCalls.upgrade().(x)*/: { def close/*<-local97*/(): Unit/*->scala::Unit#*/ }): { def close/*<-local98*/(): Unit/*->scala::Unit#*/; def flush/*<-local99*/(): Unit/*->scala::Unit#*/ } = ???/*->scala::Predef.`???`().*/
  val xs/*<-example::GenericCalls.xs.*/: List/*->scala::package.List#*/[{ def close/*<-local100*/(): Unit/*->scala::Unit#*/ }] = ???/*->scala::Predef.`???`().*/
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
  val a/*<-example::NestedMembers.a.*/: { def x/*<-local109*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  val b/*<-example::NestedMembers.b.*/: { def inner/*<-local111*/: { def x/*<-local110*/: Int/*->scala::Int#*/ } } = ???/*->scala::Predef.`???`().*/
  b/*->example::NestedMembers.b.*/.inner/*->local111*/.x
  type Customer/*<-example::NestedMembers.Customer#*/ = Record/*->example::Record#*/ { val address/*<-example::NestedMembers.Customer#address.*/: Record/*->example::Record#*/ { val city/*<-local112*/: String/*->scala::Predef.String#*/ } }
  val customer/*<-example::NestedMembers.customer.*/: Customer/*->example::NestedMembers.Customer#*/ = ???/*->scala::Predef.`???`().*/
  customer/*->example::NestedMembers.customer.*/.address/*->example::NestedMembers.Customer#address.*/.city/*->example::Record#selectDynamic().*/

object SingletonPaths/*<-example::SingletonPaths.*/:
  val a/*<-example::SingletonPaths.a.*/: { def close/*<-local113*/(): Unit/*->scala::Unit#*/ } = ???/*->scala::Predef.`???`().*/
  val b/*<-example::SingletonPaths.b.*/: a/*->example::SingletonPaths.a.*/.type = a/*->example::SingletonPaths.a.*/
  b/*->example::SingletonPaths.b.*/.close()
  val t/*<-example::SingletonPaths.t.*/: { type A/*<-local115*/ <: { def m/*<-local114*/: Int/*->scala::Int#*/ } } = ???/*->scala::Predef.`???`().*/
  def f/*<-example::SingletonPaths.f().*/(x/*<-example::SingletonPaths.f().(x)*/: t/*->example::SingletonPaths.t.*/.A/*->local115*/) = x/*->example::SingletonPaths.f().(x)*/.m
  val builder/*<-example::SingletonPaths.builder.*/: { def add/*<-local117*/(x/*<-local116*/: Int/*->scala::Int#*/): this.type; def build/*<-local119*/(): String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  builder/*->example::SingletonPaths.builder.*/.add/*->local117*/(1).build()

object WrittenTypes/*<-example::WrittenTypes.*/:
  val x/*<-example::WrittenTypes.x.*/: Any/*->scala::Any#*/ = ???/*->scala::Predef.`???`().*/
  val z/*<-example::WrittenTypes.z.*/ = x/*->example::WrittenTypes.x.*/.asInstanceOf/*->scala::Any#asInstanceOf().*/[{ def a/*<-local120*/: Int/*->scala::Int#*/ }]
  z/*->example::WrittenTypes.z.*/.a
  (/*<-local123*/new SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/ { val wheels/*<-local121*/ = 4; val range/*<-local122*/ = 1 }).range/*->scala::reflect::Selectable#selectDynamic().*/
  (???/*->scala::Predef.`???`().*/ : { def m/*<-local125*/: Int/*->scala::Int#*/ }).m
  type Repo/*<-example::WrittenTypes.Repo#*/[T/*<-example::WrittenTypes.Repo#[T]*/] = SelectableCalls/*->example::SelectableCalls.*/.Rec/*->example::SelectableCalls.Rec#*/ { def find/*<-example::WrittenTypes.Repo#find().*/(): T/*->example::WrittenTypes.Repo#[T]*/ }
  val q/*<-example::WrittenTypes.q.*/: { def id/*<-local126*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  val repo/*<-example::WrittenTypes.repo.*/: Repo/*->example::WrittenTypes.Repo#*/[{ def id/*<-local127*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
  repo/*->example::WrittenTypes.repo.*/.find/*->example::WrittenTypes.Repo#find().*/().id

object TypeMemberHolders/*<-example::TypeMemberHolders.*/:
  def other/*<-example::TypeMemberHolders.other().*/(x/*<-example::TypeMemberHolders.other().(x)*/: StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.t/*->example::StructuralTypesReflectiveCalls.t.*/.A) = x/*->example::TypeMemberHolders.other().(x)*/.m
  type U/*<-example::TypeMemberHolders.U#*/ = { type A/*<-example::TypeMemberHolders.U#A#*/ <: { def m/*<-example::TypeMemberHolders.U#A#m().*/: Int/*->scala::Int#*/ } }
  def alias/*<-example::TypeMemberHolders.alias().*/(u/*<-example::TypeMemberHolders.alias().(u)*/: U/*->example::TypeMemberHolders.U#*/)(x/*<-example::TypeMemberHolders.alias().(x)*/: u/*->example::TypeMemberHolders.alias().(u)*/.A/*->example::TypeMemberHolders.U#A#*/) = x/*->example::TypeMemberHolders.alias().(x)*/.m

object MemberKinds/*<-example::MemberKinds.*/:
  val k/*<-example::MemberKinds.k.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.kinds/*->example::StructuralTypesReflectiveCalls.kinds().*/()

object MemberOverrides/*<-example::MemberOverrides.*/:
  val v/*<-example::MemberOverrides.v.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.overrides/*->example::StructuralTypesReflectiveCalls.overrides().*/()
  val f/*<-example::MemberOverrides.f.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.overridesType/*->example::StructuralTypesReflectiveCalls.overridesType().*/()
  val n/*<-example::MemberOverrides.n.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.num/*->example::StructuralTypesReflectiveCalls.num().*/()

object AnonymousMembers/*<-example::AnonymousMembers.*/:
  val a/*<-example::AnonymousMembers.a.*/ = /*<-local142*/new SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/:
    val wheels/*<-local136*/ = 4
    def m/*<-local137*/ = 1
    var x/*<-local138*/ = 1
    lazy val l/*<-local141*/ = 1

object SelfOverrides/*<-example::SelfOverrides.*/:
  val b/*<-example::SelfOverrides.b.*/ = StructuralTypesReflectiveCalls/*->example::StructuralTypesReflectiveCalls.*/.box/*->example::StructuralTypesReflectiveCalls.box().*/()

object AppliedAliases/*<-example::AppliedAliases.*/:
  type Named/*<-example::AppliedAliases.Named#*/[T/*<-example::AppliedAliases.Named#[T]*/] = T/*->example::AppliedAliases.Named#[T]*/ &/*->scala::`&`#*/ { def name/*<-example::AppliedAliases.Named#name().*/: String/*->scala::Predef.String#*/ }
  type Id/*<-example::AppliedAliases.Id#*/[T/*<-example::AppliedAliases.Id#[T]*/] = T/*->example::AppliedAliases.Id#[T]*/
  val x/*<-example::AppliedAliases.x.*/: Named/*->example::AppliedAliases.Named#*/[{ def id/*<-local149*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
  x/*->example::AppliedAliases.x.*/.id/*->local149*/
  val z/*<-example::AppliedAliases.z.*/: Id/*->example::AppliedAliases.Id#*/[{ def id/*<-local150*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
  z/*->example::AppliedAliases.z.*/.id/*->local150*/
  type Box/*<-example::AppliedAliases.Box#*/[T/*<-example::AppliedAliases.Box#[T]*/] = { type A/*<-example::AppliedAliases.Box#A#*/ = T/*->example::AppliedAliases.Box#[T]*/ }
  val bm/*<-example::AppliedAliases.bm.*/: Box/*->example::AppliedAliases.Box#*/[{ def m/*<-local151*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
  val am/*<-example::AppliedAliases.am.*/: bm/*->example::AppliedAliases.bm.*/.A/*->example::AppliedAliases.Box#A#*/ = ???/*->scala::Predef.`???`().*/
  am/*->example::AppliedAliases.am.*/.m
  def local/*<-example::AppliedAliases.local().*/() =
    type L/*<-local154*/[T/*<-local152*/] = T/*->local152*/ &/*->scala::`&`#*/ { def name/*<-local153*/: String/*->scala::Predef.String#*/ }
    val lx/*<-local156*/: L/*->local154*/[{ def id/*<-local155*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
    lx/*->local156*/.id/*->local155*/
  def localBox/*<-example::AppliedAliases.localBox().*/() =
    type LBox/*<-local159*/[T/*<-local157*/] = { type A/*<-local158*/ = T/*->local157*/ }
    val lbm/*<-local161*/: LBox/*->local159*/[{ def m/*<-local160*/: Int/*->scala::Int#*/ }] = ???/*->scala::Predef.`???`().*/
    val lam/*<-local162*/: lbm/*->local161*/.A/*->local158*/ = ???/*->scala::Predef.`???`().*/
    lam/*->local162*/.m

object OpaqueAliases/*<-example::OpaqueAliases.*/:
  opaque type O/*<-example::OpaqueAliases.O#*/ = { def m/*<-example::OpaqueAliases.O#m().*/: Int/*->scala::Int#*/ }
  def use/*<-example::OpaqueAliases.use().*/(o/*<-example::OpaqueAliases.use().(o)*/: O/*->example::OpaqueAliases.O#*/) = o/*->example::OpaqueAliases.use().(o)*/.m/*->example::OpaqueAliases.O#m().*/

object InsertedApplies/*<-example::InsertedApplies.*/:
  object Mk/*<-example::InsertedApplies.Mk.*/:
    def apply/*<-example::InsertedApplies.Mk.apply().*/(n/*<-example::InsertedApplies.Mk.apply().(n)*/: Int/*->scala::Int#*/) = /*<-local165*/new SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/:
      val wheels/*<-local163*/ = 4
      val range/*<-local164*/ = n/*->example::InsertedApplies.Mk.apply().(n)*/
  Mk/*->example::InsertedApplies.Mk.*/(1).range/*->local164*/
  val people/*<-example::InsertedApplies.people.*/: List/*->scala::package.List#*/[Person/*->example::RecOrRefined$package.Person#*/] = ???/*->scala::Predef.`???`().*/
  people/*->example::InsertedApplies.people.*/(0).name/*->example::RecOrRefined$package.Person#name.*/

object OperatorCalls/*<-example::OperatorCalls.*/:
  def neg/*<-example::OperatorCalls.neg().*/[T/*<-example::OperatorCalls.neg().[T]*/ <: { def unary_-/*<-example::OperatorCalls.neg().[T]`unary_-`().*/ : T/*->example::OperatorCalls.neg().[T]*/ }](t/*<-example::OperatorCalls.neg().(t)*/: T/*->example::OperatorCalls.neg().[T]*/) = -/*->example::OperatorCalls.neg().[T]`unary_-`().*/t/*->example::OperatorCalls.neg().(t)*/
  val r/*<-example::OperatorCalls.r.*/: { def +:/*<-local168*/(x/*<-local167*/: Int/*->scala::Int#*/): Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  1 +:/*->local168*/ r/*->example::OperatorCalls.r.*/

object LocalClasses/*<-example::LocalClasses.*/:
  def run/*<-example::LocalClasses.run().*/() =
    class Svc/*<-local172*/(val conn/*<-local169*/: { def close(): Unit }):
      def stop/*<-local171*/() = conn/*->local169*/.close()
    class Pool/*<-local178*/[R/*<-local174*/ <: { def close(): Unit }](r/*<-local176*/: R/*->local174*/):
      def drain/*<-local177*/() = r/*->local176*/.close()
    ()

object PolyExtensionSelectable/*<-example::PolyExtensionSelectable.*/:
  class Row/*<-example::PolyExtensionSelectable.Row#*/ extends Selectable/*->scala::Selectable#*/
  extension (r/*<-example::PolyExtensionSelectable.selectDynamic().(r)*/: Row/*->example::PolyExtensionSelectable.Row#*/) def selectDynamic/*<-example::PolyExtensionSelectable.selectDynamic().*/[T/*<-example::PolyExtensionSelectable.selectDynamic().[T]*/](name/*<-example::PolyExtensionSelectable.selectDynamic().(name)*/: String/*->scala::Predef.String#*/): T/*->example::PolyExtensionSelectable.selectDynamic().[T]*/ = ???/*->scala::Predef.`???`().*/
  type R/*<-example::PolyExtensionSelectable.R#*/ = Row/*->example::PolyExtensionSelectable.Row#*/ { val id/*<-example::PolyExtensionSelectable.R#id.*/: Int/*->scala::Int#*/ }
  def id/*<-example::PolyExtensionSelectable.id().*/(r/*<-example::PolyExtensionSelectable.id().(r)*/: R/*->example::PolyExtensionSelectable.R#*/) = r/*->example::PolyExtensionSelectable.id().(r)*/.id/*->example::PolyExtensionSelectable.R#id.*/

object VarAssignments/*<-example::VarAssignments.*/:
  val k/*<-example::VarAssignments.k.*/: { var w/*<-local180*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  k/*->example::VarAssignments.k.*/.w/*->local182*/ = 1
  val j/*<-example::VarAssignments.j.*/ = k/*->example::VarAssignments.k.*/
  j/*->example::VarAssignments.j.*/.w = 2

object ExplicitCalls/*<-example::ExplicitCalls.*/:
  val x/*<-example::ExplicitCalls.x.*/: { val w/*<-local183*/: Int/*->scala::Int#*/; def m/*<-local185*/(i/*<-local184*/: Int/*->scala::Int#*/): Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  x/*->example::ExplicitCalls.x.*/.selectDynamic/*->scala::reflect::Selectable#selectDynamic().*/("w")
  x/*->example::ExplicitCalls.x.*/.applyDynamic/*->scala::reflect::Selectable#applyDynamic().*/("m", classOf/*->scala::Predef.classOf().*/[Int/*->scala::Int#*/])(1)
  val r/*<-example::ExplicitCalls.r.*/: SelectableCalls/*->example::SelectableCalls.*/.Rec/*->example::SelectableCalls.Rec#*/ { var w/*<-local186*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  r/*->example::ExplicitCalls.r.*/.w/*->local188*/ = 1

object InsertedNames/*<-example::InsertedNames.*/:
  val f/*<-example::InsertedNames.f.*/: { def apply/*<-local190*/(x/*<-local189*/: Int/*->scala::Int#*/): Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  f/*->example::InsertedNames.f.*/(1)
  val u/*<-example::InsertedNames.u.*/: { def update/*<-local193*/(i/*<-local191*/: Int/*->scala::Int#*/, v/*<-local192*/: Int/*->scala::Int#*/): Unit/*->scala::Unit#*/ } = ???/*->scala::Predef.`???`().*/
  u/*->example::InsertedNames.u.*/(0) = 1
  val m/*<-example::InsertedNames.m.*/: { def map/*<-local195*/(g/*<-local194*/: Int/*->scala::Int#*/ => Int/*->scala::Int#*/): Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  for x/*<-local196*/ <- m/*->example::InsertedNames.m.*/ yield x/*->local196*/
  val rec/*<-example::InsertedNames.rec.*/: SelectableCalls/*->example::SelectableCalls.*/.Rec/*->example::SelectableCalls.Rec#*/ { def apply/*<-local198*/(x/*<-local197*/: Int/*->scala::Int#*/): Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  rec/*->example::InsertedNames.rec.*/(1)

object BackquotedCalls/*<-example::BackquotedCalls.*/:
  val b/*<-example::BackquotedCalls.b.*/: { def `a b`/*<-local199*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  b/*->example::BackquotedCalls.b.*/.`a b`/*->local199*/

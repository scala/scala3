package example

import scala.language/*->scala::language.*/.reflectiveCalls/*->scala::language.reflectiveCalls.*/

object StructuralTypesReflectiveCalls/*<-example::StructuralTypesReflectiveCalls.*/:
  val V/*<-example::StructuralTypesReflectiveCalls.V.*/: { def scalameta/*<-local0*/: String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  V/*->example::StructuralTypesReflectiveCalls.V.*/.scalameta/*->local0*/
  type User/*<-example::StructuralTypesReflectiveCalls.User#*/ = { def name/*<-example::StructuralTypesReflectiveCalls.User#name().*/: String/*->scala::Predef.String#*/ }
  val user/*<-example::StructuralTypesReflectiveCalls.user.*/: User/*->example::StructuralTypesReflectiveCalls.User#*/ = ???/*->scala::Predef.`???`().*/
  user/*->example::StructuralTypesReflectiveCalls.user.*/.name/*->example::StructuralTypesReflectiveCalls.User#name().*/
  type Holder/*<-example::StructuralTypesReflectiveCalls.Holder#*/ = { type A/*<-example::StructuralTypesReflectiveCalls.Holder#A#*/ }
  val item/*<-example::StructuralTypesReflectiveCalls.item.*/: { type B/*<-local1*/ } = ???/*->scala::Predef.`???`().*/
  val items/*<-example::StructuralTypesReflectiveCalls.items.*/: List/*->scala::package.List#*/[{ def close/*<-local2*/(): Unit/*->scala::Unit#*/ }] = ???/*->scala::Predef.`???`().*/
  def fetch/*<-example::StructuralTypesReflectiveCalls.fetch().*/(): { def title/*<-local3*/: String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  def fetchAll/*<-example::StructuralTypesReflectiveCalls.fetchAll().*/(): { def title/*<-local4*/: String/*->scala::Predef.String#*/; def id/*<-local5*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  def stop/*<-example::StructuralTypesReflectiveCalls.stop().*/(s/*<-example::StructuralTypesReflectiveCalls.stop().(s)*/: StructuralCalls/*->example::StructuralCalls.*/.Service/*->example::StructuralCalls.Service#*/) = s/*->example::StructuralTypesReflectiveCalls.stop().(s)*/.conn/*->example::StructuralCalls.Service#conn.*/.close/*->scala::reflect::Selectable#applyDynamic().*/()
  def wrap/*<-example::StructuralTypesReflectiveCalls.wrap().*/[T/*<-example::StructuralTypesReflectiveCalls.wrap().[T]*/](v/*<-example::StructuralTypesReflectiveCalls.wrap().(v)*/: T/*->example::StructuralTypesReflectiveCalls.wrap().[T]*/): { def get/*<-local6*/: T/*->example::StructuralTypesReflectiveCalls.wrap().[T]*/ } = ???/*->scala::Predef.`???`().*/
  def config/*<-example::StructuralTypesReflectiveCalls.config().*/(): { def db/*<-local8*/: { def url/*<-local7*/: String/*->scala::Predef.String#*/ } } = ???/*->scala::Predef.`???`().*/
  def configDef/*<-example::StructuralTypesReflectiveCalls.configDef().*/(): { def db/*<-local10*/(): { def url/*<-local9*/: String/*->scala::Predef.String#*/ } } = ???/*->scala::Predef.`???`().*/
  def find/*<-example::StructuralTypesReflectiveCalls.find().*/(): { def byId/*<-local12*/(id/*<-local11*/: Int/*->scala::Int#*/): String/*->scala::Predef.String#*/ } = ???/*->scala::Predef.`???`().*/
  type Closeables/*<-example::StructuralTypesReflectiveCalls.Closeables#*/ = List/*->scala::package.List#*/[{ def close/*<-example::StructuralTypesReflectiveCalls.Closeables#close().*/(): Unit/*->scala::Unit#*/ }]
  val closeables/*<-example::StructuralTypesReflectiveCalls.closeables.*/: Closeables/*->example::StructuralTypesReflectiveCalls.Closeables#*/ = ???/*->scala::Predef.`???`().*/
  def connect/*<-example::StructuralTypesReflectiveCalls.connect().*/(c/*<-example::StructuralTypesReflectiveCalls.connect().(c)*/: { def close/*<-local13*/(): Unit/*->scala::Unit#*/ }) = ()
  val t/*<-example::StructuralTypesReflectiveCalls.t.*/: { type A/*<-local15*/ <: { def m/*<-local14*/: Int/*->scala::Int#*/ } } = ???/*->scala::Predef.`???`().*/
  def kinds/*<-example::StructuralTypesReflectiveCalls.kinds().*/(): { val v/*<-local16*/: Int/*->scala::Int#*/; var w/*<-local17*/: Int/*->scala::Int#*/; type T/*<-local20*/; type U/*<-local21*/ = Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  def overrides/*<-example::StructuralTypesReflectiveCalls.overrides().*/(): SelectableCalls/*->example::SelectableCalls.*/.Vehicle/*->example::SelectableCalls.Vehicle#*/ { val wheels/*<-local22*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  def overridesType/*<-example::StructuralTypesReflectiveCalls.overridesType().*/(): StructuralTypeMembers/*->example::StructuralTypeMembers.*/.Foo/*->example::StructuralTypeMembers.Foo#*/ { type A/*<-local23*/ = Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  trait Num/*<-example::StructuralTypesReflectiveCalls.Num#*/:
    @annotation.targetName/*->scala::annotation::targetName#*/("plus") def +/*<-example::StructuralTypesReflectiveCalls.Num#`+`().*/(n/*<-example::StructuralTypesReflectiveCalls.Num#`+`().(n)*/: Int/*->scala::Int#*/): Num/*->example::StructuralTypesReflectiveCalls.Num#*/
  def num/*<-example::StructuralTypesReflectiveCalls.num().*/(): Num/*->example::StructuralTypesReflectiveCalls.Num#*/ { def +/*<-local25*/(n/*<-local24*/: Int/*->scala::Int#*/): Num/*->example::StructuralTypesReflectiveCalls.Num#*/ } = ???/*->scala::Predef.`???`().*/
  val i3/*<-example::StructuralTypesReflectiveCalls.i3.*/ = SelectableCalls/*->example::SelectableCalls.*/.i3/*->example::SelectableCalls.i3.*/
  val mk/*<-example::StructuralTypesReflectiveCalls.mk.*/ = InferredSelectable/*->example::InferredSelectable.*/.mk/*->example::InferredSelectable.mk().*/(1)
  val anon/*<-example::StructuralTypesReflectiveCalls.anon.*/ = AnonymousMembers/*->example::AnonymousMembers.*/.a/*->example::AnonymousMembers.a.*/
  AnonymousMembers/*->example::AnonymousMembers.*/.a/*->example::AnonymousMembers.a.*/.x/*->scala::reflect::Selectable#selectDynamic().*/
  trait Box/*<-example::StructuralTypesReflectiveCalls.Box#*/:
    type A/*<-example::StructuralTypesReflectiveCalls.Box#A#*/
    def put/*<-example::StructuralTypesReflectiveCalls.Box#put().*/(a/*<-example::StructuralTypesReflectiveCalls.Box#put().(a)*/: A/*->example::StructuralTypesReflectiveCalls.Box#A#*/): Any/*->scala::Any#*/
  def box/*<-example::StructuralTypesReflectiveCalls.box().*/(): Box/*->example::StructuralTypesReflectiveCalls.Box#*/ { def put/*<-local35*/(a/*<-local33*/: A/*->example::StructuralTypesReflectiveCalls.Box#A#*/): Unit/*->scala::Unit#*/ } = ???/*->scala::Predef.`???`().*/
  val k/*<-example::StructuralTypesReflectiveCalls.k.*/: { var w/*<-local36*/: Int/*->scala::Int#*/ } = ???/*->scala::Predef.`???`().*/
  k/*->example::StructuralTypesReflectiveCalls.k.*/.w/*->local38*/ = 1

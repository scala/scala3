package example

import scala.language.reflectiveCalls

object StructuralTypesReflectiveCalls:
  val V: { def scalameta: String } = ???
  V.scalameta
  type User = { def name: String }
  val user: User = ???
  user.name
  type Holder = { type A }
  val item: { type B } = ???
  val items: List[{ def close(): Unit }] = ???
  def fetch(): { def title: String } = ???
  def fetchAll(): { def title: String; def id: Int } = ???
  def stop(s: StructuralCalls.Service) = s.conn.close()
  def wrap[T](v: T): { def get: T } = ???
  def config(): { def db: { def url: String } } = ???
  def configDef(): { def db(): { def url: String } } = ???
  def find(): { def byId(id: Int): String } = ???
  type Closeables = List[{ def close(): Unit }]
  val closeables: Closeables = ???
  def connect(c: { def close(): Unit }) = ()
  val t: { type A <: { def m: Int } } = ???
  def kinds(): { val v: Int; var w: Int; type T; type U = Int } = ???
  def overrides(): SelectableCalls.Vehicle { val wheels: Int } = ???
  def overridesType(): StructuralTypeMembers.Foo { type A = Int } = ???
  trait Num:
    @annotation.targetName("plus") def +(n: Int): Num
  def num(): Num { def +(n: Int): Num } = ???
  val i3 = SelectableCalls.i3
  val mk = InferredSelectable.mk(1)
  val anon = AnonymousMembers.a
  AnonymousMembers.a.x
  trait Box:
    type A
    def put(a: A): Any
  def box(): Box { def put(a: A): Unit } = ???
  val k: { var w: Int } = ???
  k.w = 1

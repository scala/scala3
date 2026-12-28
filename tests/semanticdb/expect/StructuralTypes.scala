package example

import reflect.Selectable.reflectiveSelectable

object StructuralTypes:
  type User = {
    def name: String
    def age: Int
  }

  type FooUser = User {
    def foo(x: Int): Int
  }

  val user = null.asInstanceOf[FooUser]
  user.name
  user.age
  val fooBar = user foo 123
  val V: Object {
    def scalameta: String
  } = new:
    def scalameta = "4.0"
  V.scalameta
end StructuralTypes

object StructuralTypeMembers:
  def beforeVal(x: b.A): b.A = x
  val b: { type A } = ???
  type U = { type A }
  def afterAlias(u: U): u.A = ???
  def beforeAlias(w: W): w.A = ???
  type W = { type A }
  type Box[T] = { type A = T }
  def boxed(b: Box[Int]): b.A = ???
  def bounded[T <: { type A }](t: T): t.A = ???
  def dependent(x: { type A }): x.A = ???
  class BoundedClass[S <: { type A }](val s: S):
    def get: s.A = ???
  trait Foo:
    type A
  def parentMember(x: Foo { type A = Int }): x.A = ???
  val c1: { type A } = ???
  val c2: { type A } = ???
  def both(x: c1.A, y: c2.A) = ()
  def stats: { def count: Int } =
    val count = 1
    ???
  def open: { def handle: Int } =
    val res: { def handle: Int } = ???
    res

object StructuralCalls:
  class S:
    def s4(a: Int): { val x: Int } = ???
  val s = new S
  s.s4(1).x
  def param(c: { def close(): Unit }) = c.close()
  def lambda(xs: List[{ def close(): Unit }]) = xs.foreach(c => c.close())
  def head(xs: List[{ def close(): Unit }]) = xs.head.close()
  val a: { def title: String } = ???
  val b = a
  b.title
  def size = early.size
  val early: { def size: Int } = ???
  def cast(x: Any) = x.asInstanceOf[{ def close(): Unit }].close()
  def bounded[T <: { def close(): Unit }](t: T) = t.close()
  class BoundedClass[S <: { def close(): Unit }](s: S):
    def run() = s.close()
  def localAlias() =
    type L = { def m: Int }
    val l: L = ???
    l.m
  val n1: { def label: String } = ???
  val n2: { def label: String } = ???
  n1.label
  n2.label
  type Resource = { type R; def acquire(): R }
  def acquire(res: Resource) = res.acquire()
  def acquireLocal(res: { type R; def acquire(): R }) = res.acquire()
  class Service(val conn: { def close(): Unit }):
    def stop() = conn.close()
  val pair: ({ def a: Int }, { def a: Int }) = ???
  pair._1.a
  pair._2.a
  val pair2: ({ def a: Int }, { def a: String }) = ???
  pair2._1.a
  pair2._2.a
  val pair3: ({ val a: Int }, { val a: String }) = ???
  val pair4: ({ def a: this.type }, { def a: Int }) = ???
  val pair5: ([T] => T => T, [T] => T => Int) = ???
  def pairOf(i: Int): ({ def a: Int }, { def a: String }) = ???
  type Pair2 = ({ def a: Int }, { def a: String })
  def pairOfT[T](t: T): ({ def a: T }, { def a: List[T] }) = ???
  case class PairBox[T](c: ({ def a: T }, { def a: List[T] }))
  def pairOfX(x: AnyRef): ({ def a: x.type }, { def a: Int }) = ???
  def pairOfId[T](t: T): ({ def id: Int; def a: T }, { def id: Int; def a: List[T] }) = ???
  type PairId[T] = ({ def id: Int; def a: T }, { def id: Int; def a: List[T] })
  trait HolderA { type A }
  def pairOfXA(h: HolderA): ({ def a: h.A }, { def a: Int }) = ???
  val i3t: SelectableCalls.Vehicle { val range: Int } = new SelectableCalls.Vehicle:
    val wheels = 4
    val range = 240
  i3t.range

object SelectableCalls:
  class Rec(elems: (String, Any)*) extends Selectable:
    private val fields = elems.toMap
    def selectDynamic(name: String): Any = fields(name)
    def applyDynamic(name: String)(args: Any*): Any = ???
  type Contact = Rec { val name: String; def greet(n: Int): String }
  val contact = Rec("name" -> "Emma").asInstanceOf[Contact]
  contact.name
  contact.greet(1)
  trait Vehicle extends reflect.Selectable:
    val wheels: Int
  val i3 = new Vehicle:
    val wheels = 4
    val range = 240
    def charge(kw: Int) = kw
  i3.range
  i3.charge(1)

object ExtensionSelectable:
  class Row extends Selectable
  extension (r: Row) def selectDynamic(name: String): Any = ???
  type R = Row { val id: Int }
  def id(r: R) = r.id

object FieldsSelectable:
  class FromFields extends Selectable:
    type Fields = (xs: List[Int])
    def selectDynamic(key: String) = List(1, 2, 3)
  def test(f: FromFields) = f.xs(0)

object OtherFileUses:
  def holder(h: StructuralTypesReflectiveCalls.Holder): h.A = ???
  def member: StructuralTypesReflectiveCalls.item.B = ???
  def call(s: advanced.Structural) = s.s1.x
  def alias(u: StructuralTypesParams.User) = u.age
  def person(p: Person) = p.name
  def items = StructuralTypesReflectiveCalls.items.head.close()
  def fetch =
    val r = StructuralTypesReflectiveCalls.fetch()
    r.title
  def fetchAll =
    val r = StructuralTypesReflectiveCalls.fetchAll()
    r.title

object InferredSelectable:
  def mk(n: Int) =
    val r = n * 2
    new SelectableCalls.Vehicle:
      val wheels = 4
      val range = r
  mk(1).range

object MemberParams:
  class Service2(val conn: { def send(msg: String): Unit })

object OtherFileResults:
  StructuralTypesReflectiveCalls.wrap(1).get
  val c = StructuralTypesReflectiveCalls.config()
  c.db.url
  val cd = StructuralTypesReflectiveCalls.configDef()
  val r = StructuralTypesReflectiveCalls.find()
  def closeables = StructuralTypesReflectiveCalls.closeables.head.close()
  val closeable: { def close(): Unit } = ???
  val w = StructuralTypesReflectiveCalls.wrap(closeable)
  val d = c.db
  d.url

object UsingReceiver:
  class Session
  given Session = Session()
  def person(using s: Session): Person = ???
  person.name

object DerivedSignatures:
  case class Svc(conn: { def close(): Unit })
  export StructuralTypesReflectiveCalls.connect
  case class P[T](c: { def get: T })
  val p: P[Int] = ???
  p._1.get

object GenericCalls:
  def upgrade(x: { def close(): Unit }): { def close(): Unit; def flush(): Unit } = ???
  val xs: List[{ def close(): Unit }] = ???
  xs.map(upgrade).head.close()
  val ys = xs.map(upgrade)
  def wrap[T](v: T): { def get: T } = ???
  val c: { def close(): Unit } = ???
  val ws = List(wrap(c))

object ConversionReceiver:
  import scala.language.implicitConversions
  class Row
  given Conversion[Row, Record { val id: Int }] = ???
  val row: Row = ???
  row.id

object NestedMembers:
  val a: { def x: Int } = ???
  val b: { def inner: { def x: Int } } = ???
  b.inner.x
  type Customer = Record { val address: Record { val city: String } }
  val customer: Customer = ???
  customer.address.city

object SingletonPaths:
  val a: { def close(): Unit } = ???
  val b: a.type = a
  b.close()
  val t: { type A <: { def m: Int } } = ???
  def f(x: t.A) = x.m
  val builder: { def add(x: Int): this.type; def build(): String } = ???
  builder.add(1).build()

object WrittenTypes:
  val x: Any = ???
  val z = x.asInstanceOf[{ def a: Int }]
  z.a
  (new SelectableCalls.Vehicle { val wheels = 4; val range = 1 }).range
  (??? : { def m: Int }).m
  type Repo[T] = SelectableCalls.Rec { def find(): T }
  val q: { def id: Int } = ???
  val repo: Repo[{ def id: Int }] = ???
  repo.find().id

object TypeMemberHolders:
  def other(x: StructuralTypesReflectiveCalls.t.A) = x.m
  type U = { type A <: { def m: Int } }
  def alias(u: U)(x: u.A) = x.m

object MemberKinds:
  val k = StructuralTypesReflectiveCalls.kinds()

object MemberOverrides:
  val v = StructuralTypesReflectiveCalls.overrides()
  val f = StructuralTypesReflectiveCalls.overridesType()
  val n = StructuralTypesReflectiveCalls.num()

object AnonymousMembers:
  val a = new SelectableCalls.Vehicle:
    val wheels = 4
    def m = 1
    var x = 1
    lazy val l = 1

object SelfOverrides:
  val b = StructuralTypesReflectiveCalls.box()

object AppliedAliases:
  type Named[T] = T & { def name: String }
  type Id[T] = T
  val x: Named[{ def id: Int }] = ???
  x.id
  val z: Id[{ def id: Int }] = ???
  z.id
  type Box[T] = { type A = T }
  val bm: Box[{ def m: Int }] = ???
  val am: bm.A = ???
  am.m
  def local() =
    type L[T] = T & { def name: String }
    val lx: L[{ def id: Int }] = ???
    lx.id
  def localBox() =
    type LBox[T] = { type A = T }
    val lbm: LBox[{ def m: Int }] = ???
    val lam: lbm.A = ???
    lam.m

object OpaqueAliases:
  opaque type O = { def m: Int }
  def use(o: O) = o.m

object InsertedApplies:
  object Mk:
    def apply(n: Int) = new SelectableCalls.Vehicle:
      val wheels = 4
      val range = n
  Mk(1).range
  val people: List[Person] = ???
  people(0).name

object OperatorCalls:
  def neg[T <: { def unary_- : T }](t: T) = -t
  val r: { def +:(x: Int): Int } = ???
  1 +: r

object LocalClasses:
  def run() =
    class Svc(val conn: { def close(): Unit }):
      def stop() = conn.close()
    class Pool[R <: { def close(): Unit }](r: R):
      def drain() = r.close()
    ()

object PolyExtensionSelectable:
  class Row extends Selectable
  extension (r: Row) def selectDynamic[T](name: String): T = ???
  type R = Row { val id: Int }
  def id(r: R) = r.id

object VarAssignments:
  val k: { var w: Int } = ???
  k.w = 1
  val j = k
  j.w = 2

object ExplicitCalls:
  val x: { val w: Int; def m(i: Int): Int } = ???
  x.selectDynamic("w")
  x.applyDynamic("m", classOf[Int])(1)
  val r: SelectableCalls.Rec { var w: Int } = ???
  r.w = 1

object InsertedNames:
  val f: { def apply(x: Int): Int } = ???
  f(1)
  val u: { def update(i: Int, v: Int): Unit } = ???
  u(0) = 1
  val m: { def map(g: Int => Int): Int } = ???
  for x <- m yield x
  val rec: SelectableCalls.Rec { def apply(x: Int): Int } = ???
  rec(1)

object BackquotedCalls:
  val b: { def `a b`: Int } = ???
  b.`a b`

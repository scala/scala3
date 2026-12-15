// An inline method of `Ops` that calls a private inline method of `Ops`, used on a subclass
// of `Ops`. The private method's type refers to a private member of `Ops`, which the
// subclass does not inherit.

class Ctx:
  type T
  def get(): T = null.asInstanceOf[T]

object Base:
  class Ops:
    private val ctx: Ctx = new Ctx
    inline def use: Unit =
      val t: ctx.T = ctx.get()
  class SubOps extends Ops:
    def x = use
  def ext(s: SubOps) = s.use

object Nested:
  class Ops:
    class B
    private val ctx: Ctx = new Ctx
    private inline def get: ctx.T = ctx.get()
    private inline def twice: (ctx.T, ctx.T) = (get, get)
    private inline def self: this.type = this
    inline def use: B =
      val p: (ctx.T, ctx.T) = twice
      val me = self
      new B
  class SubOps extends Ops
  def ext(s: SubOps): s.B = s.use

object PrivateMemberOfEnclosingClass:
  class Outer:
    private val ctx: Ctx = new Ctx
    class Inner:
      private inline def get: ctx.T = ctx.get()
      inline def use: Unit =
        val t: ctx.T = get
  class SubOuter extends Outer
  def ext(o: SubOuter, i: o.Inner) = i.use

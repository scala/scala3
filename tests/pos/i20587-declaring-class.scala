class Ctx:
  type T
  def get(): T = null.asInstanceOf[T]

object PrivateMemberInExpectedType:
  class Ops:
    private val ctx: Ctx = new Ctx
    private inline def get: ctx.T = ctx.get()
    inline def use: Unit =
      val t: ctx.T = get
    def x = use
  def ext(o: Ops) = o.use

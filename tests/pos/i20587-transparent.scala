class Ctx:
  type T
  def get(): T = null.asInstanceOf[T]

object PrivateMemberResult:
  class Ops:
    type U
    private val ctx: Ctx { type T <: U } = new Ctx { type T = U }
    private inline def get: ctx.T = ctx.get()
    transparent inline def use: Any = get
  class SubOps extends Ops:
    type U = Int
  def ext(s: SubOps): Int = s.use
  def inferred(s: SubOps): Int =
    val x = s.use
    x
  def impure: Int = (new SubOps).use
  def local: Int =
    val s = new SubOps
    s.use

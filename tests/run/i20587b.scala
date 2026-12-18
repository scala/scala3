import scala.compiletime.erasedValue

class Ctx:
  type T

class Ops:
  type U
  private val ctx: Ctx { type T <: U } = new Ctx { type T = U }
  // need to make sure ctx,T is still mapped yto Int if seen through SubOps
  private inline def kind: String = inline erasedValue[ctx.T] match 
    case _: Int => "Int"
    case _      => "unknown"
  inline def use: String = kind

class SubOps extends Ops:
  type U = Int

@main def Test =
  val s = new SubOps
  assert(s.use == "Int")

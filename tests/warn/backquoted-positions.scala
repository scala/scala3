//> using options -Wunused:all

object Test:
  def lambdas(xs: List[Int], ps: List[(Int, Int)]) =
    xs.map(`aa` => 1) // warn
    xs.map((`bb`: Int) => 1) // warn
    ps.map((`cc`, `dd`) => 1) // warn // warn
  def locals() =
    val `ee`, `ff` = 1 // warn // warn
    for `gg` <- List(1) do println() // warn
    val `ii` @ Some(_) = Option(1): @unchecked // warn
    val `jj` @ Some(kk) = Option(1): @unchecked // warn // warn
  def bound[T: Ordering as `hh`](x: T) = x.toString // warn
  def binders(o: Option[Int], a: Any) =
    o match { case `mm` @ Some(_) => 1; case _ => 2 } // warn
    a match { case `nn`: Int => 1; case _ => 2 } // warn
  def unreachable(o: Option[Int]) = o match
    case Some(_) | None => 1
    case `oo` @ Some(_) => oo.get // warn

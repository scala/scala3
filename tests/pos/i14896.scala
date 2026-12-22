object Ex  { def unapply(p: Any): Option[? <: Int] = None }
object Foo { val Ex(_) = null: @unchecked }
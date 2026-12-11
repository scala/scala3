object Ex  { def unapply(p: Any): Option[_ <: Int] = None }
object Foo { val Ex(_) = null: @unchecked }
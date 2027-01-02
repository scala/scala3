object Bounds:
  trait FBounded[+T <: FBounded[T]]

  def fbounded[M <: FBounded[M]](xs: List[FBounded[? <: M]]): List[FBounded[M]] = xs

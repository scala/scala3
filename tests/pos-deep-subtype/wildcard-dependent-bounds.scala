object Test:
  trait Rec[T <: Rec[? <: T]]
  def rec[S1 <: Rec[? <: S2], S2 <: Rec[? <: S1]](x: Rec[? <: S1]): Rec[? <: Any] = x

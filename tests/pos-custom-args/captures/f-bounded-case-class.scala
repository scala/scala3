trait B[T]

// The synthetic `fromProduct` method in the companion creates an `FB[B[Nothing]]`,
// which violates the bound of `T`. This should not be flagged by capture checking.
case class FB[T <: B[T]](v: T)

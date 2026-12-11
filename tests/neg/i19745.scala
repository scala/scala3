class C[T]
type K[T] = C[Int]
type AnyK[T] = Any

val k1 = new K {} // error
val k2: C[Int] = new K {} // error
val k3 = new AnyK {} // error
object O extends K // error

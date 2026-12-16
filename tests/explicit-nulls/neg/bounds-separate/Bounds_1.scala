// Test Null type in bounds.
// The definitions are compiled separately from their uses in Test_2.scala,
// so the uses see the bounds as they are read back from TASTy.

class Bounds {
  // T has to be nullable type
  def f1[T >: Null <: AnyRef | Null](x: T): T = x

  // Null is no longer a subtype of AnyRef, so it is impossible to apply this method directly.
  // However, defining this kind of functions is allowed.
  // We can bypass this restriction by importing unsafeNulls.
  def f2[T >: Null <: AnyRef](x: T): T = x

  def nullOf[T >: Null <: AnyRef | Null]: T = null
}

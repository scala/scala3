// The declared bound of `T` depends on `U`, so it has to be instantiated with
// the argument on the left-hand side
object Test:
  class Animal
  class Dog extends Animal
  class Inv[T]

  class Co[+T <: U => String, +U](val f: T)
  def co(xs: List[Co[?, Dog]]): List[Co[Animal => String, Animal]] = xs // error
  def wild(xs: List[Co[?, Dog]]): List[Co[? <: (Animal => String), Animal]] = xs // error

  class Contra[-T >: (U => String), -U](val put: T => Unit)
  def contra(xs: List[Contra[?, Animal]]): List[Contra[Dog => String, Dog]] = xs // error

  class FBounded[+T <: Inv[T]](val x: T)
  def fbounded(xs: List[FBounded[? <: Animal]]): List[FBounded[? <: Inv[Animal]]] = xs // error

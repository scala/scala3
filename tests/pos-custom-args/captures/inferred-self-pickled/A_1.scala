package p

// The self type of `Acc` is inferred to capture `any`. That self type must be
// pickled, or else separately compiled subclasses could not capture anything.
abstract class Acc[X] { self =>
  def apply(x: X): X
}

abstract class Trav extends Acc[Unit]:
  def traverse(): Unit
  def apply(x: Unit): Unit = traverse()

package tests.definitionClasses

trait Accumulator[T <: BigInt | BigDecimal] {
  def observe(n: T): Accumulator[T]
  def observe(bi: BigInt): Accumulator[T]
}

class DiscreteAccumulator extends Accumulator[BigInt] {
  override def observe(bi: BigInt): DiscreteAccumulator = ???
}

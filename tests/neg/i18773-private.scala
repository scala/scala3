trait Accumulator[T <: BigInt | BigDecimal]:
  def observe(n: T): Accumulator[T]
  def observe(bi: BigInt): Accumulator[T]

abstract class DiscreteAccumulator extends Accumulator[BigInt]:
  private def observe(bi: BigInt): DiscreteAccumulator = this // error

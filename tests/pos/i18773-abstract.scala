trait Accumulator[T <: BigInt | BigDecimal]:
  def observe(n: T): Accumulator[T]
  def observe(bi: BigInt): Accumulator[T]

trait Discrete extends Accumulator[BigInt]:
  def observe(bi: BigInt): Discrete

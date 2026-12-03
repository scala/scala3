trait Accumulator[T <: BigInt | BigDecimal]:
  def observe(n: T): Accumulator[T]
  def observe(bi: BigInt): Accumulator[T]

class Inline extends Accumulator[BigInt]:
  inline override def observe(bi: BigInt): Inline = this // error

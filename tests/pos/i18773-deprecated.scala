trait Accumulator[T <: BigInt | BigDecimal]:
  def observe(n: T): Accumulator[T]
  def observe(bi: BigInt): Accumulator[T]

class Deprecated extends Accumulator[BigInt]:
  @deprecated("no", "1") override def observe(bi: BigInt): Deprecated = this

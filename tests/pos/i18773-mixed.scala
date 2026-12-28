trait Accumulator[T <: BigInt | BigDecimal]:
  def observe(n: T): Accumulator[T]
  def observe(bi: BigInt): Accumulator[T]

class Base extends Accumulator[BigInt]:
  override def observe(bi: BigInt): Accumulator[BigInt] = this

trait Impl extends Accumulator[BigInt]:
  override def observe(bi: BigInt): Accumulator[BigInt] = this

class Mixed extends Base with Impl

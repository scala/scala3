class DiscreteAccumulator extends Accumulator[BigInt]:
  override def observe(bi: BigInt): DiscreteAccumulator = this
class Inferred extends Accumulator[BigInt]:
  override def observe(bi: BigInt) = this // error

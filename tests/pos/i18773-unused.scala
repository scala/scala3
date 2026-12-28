//> using options -Wunused:all -Werror
trait Accumulator[T <: BigInt | BigDecimal]:
  def observe(n: T): Accumulator[T]
  def observe(bi: BigInt): Accumulator[T]

class Named extends Accumulator[BigInt]:
  def observe(bi: BigInt): Named = { println(); this }

val anonymous: Accumulator[BigInt] = new Accumulator[BigInt]:
  def observe(bi: BigInt): Accumulator[BigInt] = { println(); this }

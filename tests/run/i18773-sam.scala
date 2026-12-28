import scala.language.unsafeNulls

trait Accumulator[T <: BigInt | BigDecimal]:
  def observe(n: T): Accumulator[T]
  def observe(bi: BigInt): Accumulator[T]
  def observeGeneric(n: T): Accumulator[T] = observe(n)
  def observeExact(bi: BigInt): Accumulator[T] = observe(bi)

trait Discrete extends Accumulator[BigInt]:
  def observe(bi: BigInt): Discrete

object Test:
  def main(args: Array[String]): Unit =
    val d: Discrete = bi => { println(s"lambda $bi"); null }
    d.observe(BigInt(1))
    d.observeGeneric(BigInt(2))
    d.observeExact(BigInt(3))

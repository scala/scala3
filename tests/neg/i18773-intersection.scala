trait A
trait B

trait Pair[T <: BigInt | BigDecimal]:
  def observe(n: T): A
  def observe(bi: BigInt): B

class Both extends Pair[BigInt]:
  override def observe(bi: BigInt) = new A with B {} // error

val ab: A & B = Both().observe(BigInt(1)) // error

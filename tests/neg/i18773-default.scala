trait Defaulted[T <: BigInt | BigDecimal]:
  def observe(n: T): Defaulted[T]
  def observe(bi: BigInt = BigInt(0)): Defaulted[T]

class WithDefault extends Defaulted[BigInt]:
  override def observe(bi: BigInt): WithDefault = this

val observed = WithDefault().observe() // error

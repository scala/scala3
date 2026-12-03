class D extends JAccumulator[java.math.BigInteger]:
  override def observe(bi: java.math.BigInteger): D = this
class DI extends JAccumulator[java.math.BigInteger]:
  override def observe(bi: java.math.BigInteger) = this // error

import java.math.{BigDecimal as JBigDecimal}
import java.math.{BigInteger as JBigInteger}

opaque type CurrencyValue = BigDecimal

extension (value: CurrencyValue)
  def negate: CurrencyValue = value.bigDecimal.negate().nn

def testBigDecimalConversion(jbd: JBigDecimal): BigDecimal = jbd
def testBigIntConversion(jbi: JBigInteger): BigInt = jbi
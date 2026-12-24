import java.lang.invoke.MethodHandle
import scala.quoted.*

inline def test[T] = ${testImpl[T]}

def testImpl[T: Type](using Quotes): Expr[T] =
  '{
    val handle: MethodHandle = ???
    val x: T = ??? //Works
    val res: T = handle.invokeExact()  //Crashes compiler
    res
  }

import language.experimental.captureChecking
import scala.util.Try

// A reference to a by-name parameter `x: => T` has type `T @retainsByName[any]`.
// That type can be inferred as a type argument, both in the parent type of a
// class and in the type of a closure.

class F[T](cons: => T)
class F2[T](cons: => T) extends F(cons)

object Test:
  def tryMethods(expr: => String): Unit =
    Try(expr).recoverWith:
      case e: Exception => Try("a")

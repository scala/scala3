// scalajs: --skip

import java.lang.invoke.*

object Test:
  def main(args: Array[String]): Unit =
    val idString = MethodHandles.identity(classOf[String])
    val idInt = MethodHandles.identity(classOf[Int])

    // invokeExact throws a WrongMethodTypeException unless the descriptor matches exactly
    assert(Macro.call[String](idString, "a") == "a")
    assert(Macro.call[Int](idInt, 1) == 1)

    assert(Macro.captured(idString) == "captured")

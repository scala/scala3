//> using options -deprecation -Wunused:nowarn

import scala.annotation.nowarn

@deprecated
case object B {
  inline def use: Any = B
}

@nowarn
object Test {
  val x = A.use // defined in Lib.scala: warns
  val y = B.use // defined in this file: no warning
}

@nowarn // warn unused
object Warn {
  @nowarn
  val x = A.use // defined in Lib.scala: warns
}

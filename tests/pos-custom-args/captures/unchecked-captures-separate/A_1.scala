import scala.annotation.unchecked.uncheckedCaptures
import caps.unsafe.untrackedCaptures

class Unit1:
  @untrackedCaptures @uncheckedCaptures var pickled: Map[String, () => Int] = Map()
  @untrackedCaptures @uncheckedCaptures var action: () => Unit = () => ()

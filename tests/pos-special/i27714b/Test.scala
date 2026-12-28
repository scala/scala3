// Compiled with `-sourcepath tests/pos-special/i27714b/sourcepath`,
// so `p.Plain` is loaded from the source path, here first through a wildcard import.
import p.*

class Test {
  val viaCreator = Plain(1)
}

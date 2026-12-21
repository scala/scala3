package p
import language.experimental.captureChecking
import caps.*

class File

// The inferred type of `l`, with (f: File^{C}) as parameter type, is pickled, so
// `l` does not need an explicit type
object O:
  val l = List([C^] => (f: File^{C}) => f)

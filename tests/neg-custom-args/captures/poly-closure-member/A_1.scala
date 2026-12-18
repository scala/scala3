package p
import language.experimental.captureChecking
import caps.*

class File

// Inferred polymorphic closure member type is pickled into TASTy
object O:
  val l = List([C^] => (f: File^{C}) => f)

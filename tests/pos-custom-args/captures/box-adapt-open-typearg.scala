import language.experimental.captureChecking
import language.experimental.separationChecking

// The implicit argument `$conforms[Array[Any]]` of `transpose` is box-adapted before
// the capture set of its type argument is constrained by the expected type. The capture
// set of the adaptation's environment must stay open so that it can still grow.
object Test1:
  Array[Array[Any]]().transpose.isEmpty
object Test2:
  val x = Array[Array[Any]]().transpose.isEmpty
object Test3:
  def f = Array[Array[Any]]().transpose.isEmpty
object Test4:
  def f =
    Array[Array[Any]]().transpose.isEmpty
    ()
object Test5:
  def f =
    val x = Array[Array[Any]]().transpose.isEmpty
    ()

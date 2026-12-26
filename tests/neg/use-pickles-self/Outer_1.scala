package test
import language.experimental.captureChecking

object Cap extends caps.SharedCapability:
  def use() = ()

// The use sets of `Inner` and its constructor are inferred. The references of
// `Inner` to itself are not part of them.
class Outer uses Cap:
  object Inner:
    def n(): Unit = { Cap.use(); Inner.n() }
    val self = Inner

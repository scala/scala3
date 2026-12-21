package p
import language.experimental.captureChecking

class File

// Inferred capture sets in contravariant positions are pickled with the inferred
// result types, so other compilation units see them as well
object O:
  def sink[T]: T -> Unit = _ => ()
  def mk1(io: File^) = Some((f: File^{io}) => ())
  def mk2(io: File^) = Some(sink[File^{io}])
  def mk3(io: File^) =
    val g = (f: File^{io}) => ()
    Some(g)

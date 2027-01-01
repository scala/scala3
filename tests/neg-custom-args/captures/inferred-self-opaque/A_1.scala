package p
import caps.*

class File:
  def read(): Int = 0

// Non-final class with named `self =>` and an `opaque type`.
// Without preserving `selfSym` and its outer opaque-alias `RefinedType` wrapper
// in `copyInferred.updateInfo`, compiling this file crashes the compiler with
// `java.lang.AssertionError: assertion failed: NoType` in `ElimOpaque.transform`.
class OpaqueNamedSelf(f: File^):
  self =>
  opaque type T = Int
  def make(): T = f.read()
  def read(t: T): Int = t
  val g = () => f

// Effectively sealed (`final`) class with named `self =>` and an `opaque type`.
// `Setup` buries `CapturingType` underneath the opaque-alias `RefinedType`, so
// `rememberSelfType` must strip refinements (and `copyInferred.updateInfo` must
// preserve them) to avoid both crashing in `ElimOpaque` and dropping `{f}` on self.
final class FinalOpaqueNamedSelf(val f: File^):
  self =>
  opaque type Token = Int
  def makeToken(): Token = f.read()
  def readToken(t: Token): Int = t
  def use(): Int = readToken(makeToken())

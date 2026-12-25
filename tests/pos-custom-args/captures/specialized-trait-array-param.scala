//> using options -language:experimental.specializedTraits
import language.experimental.captureChecking
import language.experimental.separationChecking

// The constructor of `Vec` has result type `Vec[T]^{elems.rd}`. The reference to
// `elems` in it has to be substituted when the constructor is applied in the
// generated specialization.
trait Num[T]:
  def zero: T

inline trait Vec[T: {Specialized, Num}](elems: Array[T]):
  def length = elems.length
  def first: T = if length == 0 then summon[Num[T]].zero else elems(0)

object Vec:
  inline def apply[T: {Specialized, Num}](elems: Array[T]) =
    new Vec[T](elems) {}

def test =
  given Num[Int]:
    def zero = 0
  val v = Vec[Int](Array(1, 2, 3))
  v.first

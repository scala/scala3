import language.experimental.separationChecking
import scala.collection.{immutable, mutable}

// The arrays in which these collections store their elements are not tracked, so the
// collections can be created and stored like other mutable collections.
class C:
  private val buf = new mutable.ArrayBuffer[Int]
  private val buf2 = mutable.ArrayBuffer(1, 2)
  private val deque = new mutable.ArrayDeque[Int]
  private val stack = mutable.Stack[Int]()
  private val queue = mutable.Queue.empty[Int]
  private val builder = new immutable.VectorBuilder[Int]
  private val builder2: immutable.VectorBuilder[Int] = new immutable.VectorBuilder[Int]
  private val list = new mutable.ListBuffer[Int]
  private val map = mutable.HashMap.empty[Int, Int]

def pure(c: C): C = c
def test = pure(new C)

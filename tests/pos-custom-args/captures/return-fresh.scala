import language.experimental.separationChecking
import caps.Mutable

class Ref extends Mutable:
  private var x = 0
  def get: Int = x

class Ctx

// Returned expressions are checked like the last expression of a method's body
def single(b: Boolean): Ref^ =
  if b then return Ref()
  Ref()

def array(b: Boolean): Array[Int] =
  if b then
    val result = new Array[Int](1)
    return result
  new Array[Int](2)

def parameter(b: Boolean, r: Ref^): Ref^{r} =
  if b then return r
  r

def nested(b: Boolean): Int =
  def inner(): Ref^ =
    if b then return Ref()
    Ref()
  if b then return inner().get
  0

def contextual(b: Boolean): Ctx ?=> Int =
  if b then return 1
  2

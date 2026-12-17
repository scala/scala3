import language.experimental.modularity

class Ctx

abstract class Denot:
  def name(using Ctx): String

// The `copy` method of `MissingRef` has the precise refinement `MissingRef { val name: name.type }`
// as result type. The member `name` it refines is overloaded with the inherited method `name`.
case class MissingRef(tracked val name: String)(using Ctx) extends Denot:
  def name(using Ctx): String = name

def test(using Ctx) =
  val r = MissingRef("x")
  val r2 = r.copy(name = "y")

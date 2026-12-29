import language.experimental.captureChecking

class W[C^](val actions: List[() ->{C} Unit]):
  def run(): Unit = actions.head()
  def runAll[T](x: T): Unit = actions.foreach(a => a())

class Outer[C^](val actions: List[() ->{C} Unit]):
  class Inner:
    def run(): Unit = actions.head()

// The capture set parameter `C` in the use set of `run` is seen as `D` at the call
def test[D^](w: W[D]^{D}, o: Outer[D]^{D}) =
  val f: () ->{D} Unit = () => w.run()
  val g: () ->{D} Unit = () => w.runAll[Int](1)
  val i = o.Inner()
  val h: () ->{D} Unit = () => i.run()

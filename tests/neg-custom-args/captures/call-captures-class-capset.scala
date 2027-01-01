import language.experimental.captureChecking

class W[C^](val actions: List[() ->{C} Unit]):
  def run(): Unit = actions.head()

def test[D^, E^](w: W[D]) =
  val f: () ->{D} Unit = () => w.run()
  val g: () ->{E} Unit = () => w.run() // error
  val h: () -> Unit = () => w.run() // error


object One:
  extension (s: String)
    def wow: Unit = println(s)

object Two:
  extension (i: Int)
    def wow: Unit = println(i)

object Three:
  extension (i: Int)
    def wow: Unit = println(i)

object Fails:
  import One.*
  def test: Unit =
    import Two.*
    5.wow
    "five".wow // error

object AlsoFails:
  extension (s: Boolean)
    def wow = println(s)
  import One.*
  import Two.*
  def test: Unit =
    5.wow // error
    "five".wow // error

object Fails2:
  import One.*
  import Two.*
  import Three.*
  def test: Unit =
    5.wow // error
    "five".wow // ok

object Fails3:
  import One.*
  import Two.wow
  def test: Unit =
    5.wow // ok
    "five".wow // error

object Fails4:
  import Two.wow
  import One.*
  def test: Unit =
    5.wow // ok
    "five".wow // error

object Fails5:
  import One.wow
  import Two.wow
  import Three.wow
  def test: Unit =
    5.wow // error
    "five".wow // ok
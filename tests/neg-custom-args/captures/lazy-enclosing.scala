import language.experimental.captureChecking

// A lazy val or object in an enclosing scope is charged as a path, together
// with the captures of its initializer, instead of charging its prefix.

class IO extends caps.SharedCapability
val globalIO: IO = IO()

object O:
  lazy val x: IO = IO()
  lazy val y: Int = { globalIO; 1 }
  object Inner:
    val z = globalIO
  object Pure:
    val k = 1

  def test1: () -> Any = () => x        // error
  def test2: () -> Any = () => y        // error
  def test3: () -> Any = () => Inner    // error
  def test4: () -> Any = () => Inner.z  // error
  def test5: () -> Any = () => Pure.k   // ok
  def test6: () -> Any = () => Pure     // ok

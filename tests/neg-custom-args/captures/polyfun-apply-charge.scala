import language.experimental.captureChecking

class File:
  def use(): Unit = ()

// Applying a polymorphic function inside a closure must charge the function
// to the closure, just like applying a monomorphic function does.

def test(f: File^, pf: ([T] -> () -> Unit)^{f}, pc: ([C^] -> () -> Unit)^{f}, g: (() -> () -> Unit)^{f}): Unit =
  val a: () -> Unit = () => pf[Int]()          // error, was ok
  val b: () -> () -> Unit = () => pf.apply[Int] // error, was ok
  val c: () -> Unit = () => pc[{}]()           // error, was ok
  val d: () -> Unit = () => { val q = pf; q[Int]() } // error
  val e: () -> Unit = () => g()()              // error

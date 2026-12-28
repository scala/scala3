import language.experimental.captureChecking

class File:
  def use(): Unit = ()

def test(f: File^, pf: ([T] -> () -> Unit)^{f}, pc: ([C^] -> () -> Unit)^{f}, pure: [T] -> () -> Unit): Unit =
  val a: () ->{f} Unit = () => pf[Int]()
  val b: () ->{pf} () -> Unit = () => pf.apply[Int]
  val c: () ->{f} Unit = () => pc[{}]()
  val d: () -> Unit = () => pure[Int]()

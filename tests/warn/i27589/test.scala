//> using options -Wunused:patvars

def pair(): (Int, Int) = (1, 2)

@main def test(): Unit =
  val r1 = M.run(false) { val (a, b) = pair(); a + b }      // no warning
  val r2 = M.run(true) { val (a, b) = pair(); a + b }       // nowarn, was warning
  println(r1 + r2)

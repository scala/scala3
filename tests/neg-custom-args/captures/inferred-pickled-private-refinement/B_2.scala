package p
import caps.*

// Separate-compilation soundness exploit (pure CC, no separationChecking required):
// without rejecting `box` in A_1.scala, all three files compile cleanly and running
// `p.Test` throws `RuntimeException: USE AFTER CLOSE` because `h.box.x = PrivBox2(h.r2, h.r1)`
// swaps `r1` and `r2` while `h.get1` still claims `File^{r1}`.
@main def Test(): Unit =
  withFile: r1 =>
    var escaped: File^{r1} = r1
    withFile: r2 =>
      val h = new PrivRefHolder(r1, r2) // error: A_1.scala did not compile
      h.box.x = PrivBox2(h.r2, h.r1)
      escaped = h.get1
    escaped.read()

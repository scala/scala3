package q
import p.*

def testOk(c: Counter^) =
  val _: () ->{c} Unit = c.incr
  val _: () ->{c} Unit = c.decr
  val _: () ->{c.rd} Int = c.read

def testErr(c: Counter^) =
  val _: () -> Unit = c.incr       // error
  val _: () ->{c.rd} Unit = c.incr // error
  val _: () -> Int = c.read        // error

package p
import caps.*
import caps.unsafe.untrackedCaptures

class Console extends SharedCapability:
  @untrackedCaptures var closed = false
  def log(s: String): Unit =
    if closed then throw new RuntimeException("USE AFTER CLOSE")

class Outer(val c: Console):
  class Inner(x: Int):
    // Primary constructor is pure; auxiliary constructor uses `c` during initialization.
    // Its inferred use set must be pickled so separate compilation charges `o.c`.
    def this() =
      this(0)
      c.log("aux")

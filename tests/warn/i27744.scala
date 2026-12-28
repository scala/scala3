//> using options -Wunused:privates

import language.experimental.captureChecking

class C extends caps.Mutable:
  private update def f(): Unit = () // nowarn
  update def g(): Unit = f()

class D extends caps.Mutable:
  private update def f(): Unit = () // warn
  update def g(): Unit = ()

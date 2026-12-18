import language.experimental.captureChecking

class IO extends caps.SharedCapability

def runF[T](op: () => T): T = op()

class D(io: IO):
  def use() = io
  def f: () -> D = () => this  // error
  def g: () -> this.type = () => runF(() => this)  // error

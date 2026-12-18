import language.experimental.captureChecking

// A `this.type` result of a by-name argument or closure is not widened
// when the result is boxed or unboxed.
def run[T](op: => T): T = op
def runF[T](op: () => T): T = op()

class C:
  def a: this.type = synchronized { this }
  def b: this.type = run { this }
  def c: this.type = run(this)
  def d: this.type = runF(() => this)

class IO extends caps.SharedCapability

class D(io: IO):
  def use() = io
  def a: this.type = synchronized { this }
  def b: this.type = run { this }
  def d: this.type = runF(() => this)

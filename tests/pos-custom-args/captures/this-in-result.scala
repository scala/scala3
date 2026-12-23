// `this` in the result capture set makes the class reference itself. Testing
// whether `this` is already accounted for must not force its capture set to
// be empty.
class Cell(init: Int):
  def set(x: Int): Cell^{this} = this

object Nested:
  class Cell(init: Int):
    def set(x: Int): Cell^{this} = this

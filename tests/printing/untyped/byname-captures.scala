import language.experimental.captureChecking

class C:
  def byName(x: => Int, y: -> Int, a: AnyRef^, z: ->{a} Int, s: => String | Null) = x

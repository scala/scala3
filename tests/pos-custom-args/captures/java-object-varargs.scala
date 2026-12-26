import language.experimental.captureChecking

class C { def foo(x: Int) = x }

object Test:
  val pi = 3.14

  // The inferred element type of the varargs array is `FromJavaObject`.
  def print(): Unit =
    System.out.printf("pi = %6.4f\n", pi)

  // Here it is `Class[? <: FromJavaObject]`.
  val m = classOf[C].getDeclaredMethod("foo", classOf[Int])

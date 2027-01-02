//> using options -opt -opt-inline:<sources>
// scalajs: --skip
// (JVM-only, tests serialization)

import java.io.*

object Outer {
  final class Add(val n: Int) extends AnyVal {
    @inline def function: Int => Int = i => i + n
  }
}

object Test {
  def make: Int => Int = new Outer.Add(1).function

  def main(args: Array[String]): Unit = {
    val bytes = new ByteArrayOutputStream
    new ObjectOutputStream(bytes).writeObject(make)
    val in = new ObjectInputStream(new ByteArrayInputStream(bytes.toByteArray))
    println("ok " + in.readObject.asInstanceOf[Int => Int](9))
  }
}

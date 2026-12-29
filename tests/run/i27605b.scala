// scalajs: --skip
import java.lang.invoke.*

object Test:
  def arg(h: MethodHandle): Object =
    (() => { class C; h.invoke(new C): Object })()

  def main(args: Array[String]): Unit =
    println(arg(MethodHandles.identity(classOf[Object])).getClass)

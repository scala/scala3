import java.lang.invoke.MethodHandle

inline def foo[A](h: MethodHandle, a: A): Unit =
  h.invoke(a): Unit

def bar(): Unit = foo(???, "hi")

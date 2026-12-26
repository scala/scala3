import language.experimental.captureChecking

class Box[T] extends caps.ExclusiveCapability
class Plain[T]
class Two[K, V]

def f[F[_]]: F[Int] = ???
def g[F[_, _]]: F[Int, Int] = ???

def test =
  val a: Box[Int]^{} = f[[X] =>> Box[X]^{}]
  val c: Two[Int, Int]^{} = g[[K, V] =>> Two[K, V]^{}]
  val d = f[Plain]

def higher[F[_]](x: F[Int]^{}): F[Int]^{} = x

import language.experimental.captureChecking

class Box[T] extends caps.ExclusiveCapability
class Plain[T]
class State[T] extends caps.Stateful
class Two[K, V]
type Alias[T] = Plain[T]

def f[F[_]]: F[Int] = ???
def g[F[_, _]]: F[Int, Int] = ???

def test(io: caps.SharedCapability) =
  f[Box^{}] // error
  f[Box^] // error
  f[Plain^{}] // error
  f[State^{}] // error
  f[Array^{}] // error
  f[Alias^{}] // error
  f[Plain^{io}] // error
  g[Two^{}] // error
  f[([X] =>> Box[X])^{}] // error

def higher[F[_]](x: F[Int]^{}): Unit =
  f[F^{}] // error

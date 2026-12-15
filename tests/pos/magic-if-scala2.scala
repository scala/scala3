// Scala 2 style `if` must keep working under `magic`.
import language.experimental.magic

def g(n: Int): Int =
  if (n < 0) return -1
  n

def h(n: Int): Int =
  if n > 0 then
    return 1
  n

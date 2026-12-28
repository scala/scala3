import language.experimental.separationChecking
import caps.Mutable

class Ref extends Mutable
class Base[+Y]
class Sub[X, +Y] extends Base[Y]

// Only one of the type arguments of `Sub` is adapted to a read-only type
def test(x: Sub[Int, Ref^]): Base[Ref] = x

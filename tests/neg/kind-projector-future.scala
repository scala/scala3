//> using options -source future -Xkind-projector

trait Foo[F[_]]
class Bar1 extends Foo[Either[Int, *]] // error
class Bar2 extends Foo[λ[x => Either[Int, x]]] // error

//> using options -source 3.11 -Xkind-projector -Werror

// kind-projector syntax is not deprecated before 3.12
trait Foo[F[_]]
class Bar1 extends Foo[Either[Int, *]]
class Bar2 extends Foo[λ[x => Either[Int, x]]]

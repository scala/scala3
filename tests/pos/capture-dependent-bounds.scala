object AliasAndPaths:
  trait Evidence[+X]
  type Bound[X] = Evidence[X]
  trait Aliased[+X <: Bound[X]]

  def alias[M <: Bound[M], N <: M & Bound[N]](
      xs: List[Aliased[? <: N]]
  ): List[Aliased[M]] = xs

  trait Family:
    type Upper[+X]
    trait Captured[+X <: Upper[X]]

    def dependent[M <: Upper[M], N <: M & Upper[N]](
        xs: List[Captured[? <: N]]
    ): List[Captured[M]] = xs

  trait Pair[+X <: Evidence[Y], +Y <: Evidence[X]]

  def mutual[M1 <: Evidence[M2], M2 <: Evidence[M1],
      N1 <: M1 & Evidence[N2], N2 <: M2 & Evidence[N1]](
      xs: List[Pair[? <: N1, ? <: N2]]
  ): List[Pair[M1, M2]] = xs

object Unrelated:
  trait Evidence[+X]
  type Bound[X] = Evidence[X]
  trait Aliased[+X <: Bound[X]]

  def alias[M <: Bound[M], N <: Bound[N]](
      xs: List[Aliased[? <: N]]
  ): List[Aliased[M]] = xs // error

  trait Family:
    type Upper[+X]
    trait Captured[+X <: Upper[X]]

    def cross(f: Family, g: Family)(
        xs: List[f.Captured[?]]
    ): List[g.Captured[?]] = xs // error

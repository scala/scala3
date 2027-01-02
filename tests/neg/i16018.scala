object Bounds:
  class Inv[T]
  class Co[+T]
  class Contra[-T]

  def co[M](xs: List[Co[? >: M]]): List[Co[M]] = xs // error
  def contra[M](xs: List[Contra[? <: M]]): List[Contra[M]] = xs // error
  def inv[M](xs: List[Inv[? <: M]]): List[Inv[M]] = xs // error

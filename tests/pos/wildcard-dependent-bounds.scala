object Test:
  trait A
  trait B extends A

  class Dep[+T <: U, +U]
  def dep(xs: List[Dep[?, B]]): List[Dep[B, A]] = xs

  // The bound of `V` is only known to be `A` once `U` has been narrowed
  class Chain[T <: A, U <: T, V <: U]
  def chain(xs: List[Chain[?, ?, ?]]): List[Chain[? <: A, ? <: A, ? <: A]] = xs

  trait Node[E]
  trait Edge[N]
  trait Graph[N <: Node[E], E <: Edge[N]]
  def mutual(xs: List[Graph[?, ?]]): List[Graph[? <: Node[?], ? <: Edge[?]]] = xs
  def mutual2(xs: List[Graph[?, ?]]): List[Graph[? <: Node[? <: Edge[?]], ? <: Edge[?]]] = xs

  // The bound of `T` is only known to be `A` from the bound of `U`
  class Forward[T <: U, U <: A]
  def forward(xs: List[Forward[?, ?]]): List[Forward[? <: A, ? <: A]] = xs

  trait Entity
  trait Key[E]
  class Repo[K <: Key[E], E <: Entity]
  def repo(xs: List[Repo[?, ?]]): List[Repo[? <: Key[? <: Entity], ? <: Entity]] = xs

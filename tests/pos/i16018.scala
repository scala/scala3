// The case from the issue
object Main:
  class Shape
  class SourceShape[+T] extends Shape
  class Graph[+S <: Shape, +M]
  class Source[+Out, +Mat] extends Graph[SourceShape[Out], Mat]

  def immutableSeq[T](iterable: java.lang.Iterable[T]): Seq[T] = ???

  def combine[T, M](sources: java.util.List[? <: Graph[SourceShape[T], ? <: M]]): Seq[Graph[SourceShape[T], M]] =
    immutableSeq(sources).collect:
      case source: Source[T, M] @unchecked => source
      case other => other

// The wildcard's own bound must be kept in addition to the declared bound
object Bounds:
  class Co[+T]
  class Contra[-T]
  class CoBounded[+T <: AnyRef]

  def co[M](xs: List[Co[? <: M]]): List[Co[M]] = xs
  def contra[M](xs: List[Contra[? >: M]]): List[Contra[M]] = xs
  def both[M](xs: List[CoBounded[? <: M]]): List[CoBounded[M & AnyRef]] = xs

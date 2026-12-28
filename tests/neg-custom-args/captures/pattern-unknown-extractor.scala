import caps.*

// Extractor returning an Option of a generic tuple for unapplySeq.
object Ex:
  def unapplySeq(x: Int): Option[List[() => Unit] *: Seq[Int] *: EmptyTuple] = None

def test(n: Int): List[() -> Unit] = n match
  case Ex(l, rest*) => l // error
  case _ => Nil

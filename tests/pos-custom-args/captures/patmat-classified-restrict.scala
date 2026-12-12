import caps.*

trait Buf extends Unscoped:
  def add(x: Int): Unit = ()

// A successful type test against a class classified as Unscoped shows that the
// scrutinee keeps only capabilities classified as Unscoped: the binder gets the
// capture set {xs.only[Unscoped]}.
def narrow(xs: AnyRef^): Buf^{xs.only[Unscoped]} = xs match
  case b: Buf => b // ok: b only keeps the unscoped capabilities of xs since Buf is classified as Unscoped
  case _ => ???

// The binder still captures xs
def escape(xs: AnyRef^): () ->{xs.only[Unscoped]} Unit = xs match
  case b: Buf => () => b.add(1) // ok
  case _ => () => ()

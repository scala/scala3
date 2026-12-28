object Test extends App {

  trait C[T] {
    def t: T
  }

  def b: Option[C[?]] = None

  def c = b match {
    case Some(b) => b.t
  }

}

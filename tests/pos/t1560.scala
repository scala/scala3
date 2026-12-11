object Test extends App {

  trait C[T] {
    def t: T
  }

  def b: Option[C[_]] = None

  def c = b match {
    case Some(b) => b.t
  }

}

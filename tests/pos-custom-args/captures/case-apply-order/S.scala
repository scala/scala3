import caps.*

case class S(src: String) extends Stateful:
  var tok = 0
  update def nextToken(): Unit = tok += 1

object B {
  def x: Long = A.x

  def main(args: Array[String]): Unit = assert(args(0).toLong == x)
}

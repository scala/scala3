object Main {
  def main(args: Array[String]): Unit = {
    val n = args(0).toInt
    assert(size() == n)
    assert(inlineSize() == n)
  }
}

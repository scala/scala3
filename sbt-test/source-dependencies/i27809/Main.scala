object Main {
  def main(args: Array[String]): Unit = {
    val n = args(0).toInt
    assert(UseMax.value == n)
    assert(UseTransparentMax.value == n)
    assert(UseLabel.value == s"v=s$n")
  }
}

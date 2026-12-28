object Test {
  def pz: java.lang.Double = 0.0
  def nz: java.lang.Double = -0.0
  def nan: java.lang.Double = Double.NaN

  def main(args: Array[String]): Unit = {
    println(pz == nz)
    println(nan == nan)

    // Also when only one side is boxed in the source:
    val d: Double = Double.NaN
    println(d == nan)

    // Same values and same static type, but read from vals:
    val pzV = pz
    val nzV = nz
    println(pzV == nzV)
    println((pzV: java.lang.Double) == (nzV: java.lang.Double))
  }
}

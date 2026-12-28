object Lib {
  inline def max(): Int = Limits.MAX
  transparent inline def transparentMax(): Int = Limits.MAX
  inline def label(): String = "v=" + Name.name
}

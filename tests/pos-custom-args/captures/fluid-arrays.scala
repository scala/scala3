import language.experimental.separationChecking

// Parameters of methods that are not capture checked, such as Java methods, have <fluid>
// capture sets. This also holds for arrays, which are stateful under separation checking.
def test(a: Array[Int], b: Array[Int]^) =
  java.util.Arrays.hashCode(a)
  java.util.Arrays.hashCode(b)
  java.util.Arrays.hashCode(new Array[Int](3))
  java.util.Arrays.fill(b, 1)

object EnumerationTests {
  object E extends Enumeration {
    val A, B = Value
  }

  def apply(): Unit = {
    val builder = E.ValueSet.newBuilder
    builder += E.A
    builder += E.B
    val vs = builder.result()
    assert(vs.contains(E.A))
    assert(vs.contains(E.B))
  }
}

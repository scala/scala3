class A:
  class B

  private inline def inlineB: B = B()

  inline def inlineU: Unit =
    val b: B = inlineB

  inlineU

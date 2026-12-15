object UseTransitive:
  def use(c: Transitive_SCALA_ONLY): Unit =
    val l: java.util.logging.Logger = c.log
    val n: org.w3c.dom.Node = c.node

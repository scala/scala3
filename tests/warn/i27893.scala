//> using options -Wunused:all

object Reported {
  def f(s: String): Int = {
    var i = 0
    var prev = false // nowarn, read in the condition of an if that increments n
    var n = 0
    while (i < s.length) prev = {
      val c = s.charAt(i)
      i += 1
      if (prev) n += 1
      c.isLower
    }
    n
  }
}

object CondGuardsCall {
  def sink(): Unit = ()
  def go(b: Boolean): Unit = {
    var flag = false // nowarn, read in the condition of an if that calls sink
    flag = {
      if (flag) sink()
      b
    }
  }
}

object ScrutineeGuardsAssign {
  def go(): Int = {
    var i = 0 // nowarn, read as the scrutinee of a match that increments n
    var n = 0
    i = {
      i match {
        case 0 => n += 1
        case _ => ()
      }
      1
    }
    n
  }
}

object PureCycleInCond {
  def go(): Unit = {
    var i = 0 // warn, both branches are pure so the value only cycles
    i = if (i > 0) 1 else 2
  }
}

object ReadInBranch {
  def go(b: Boolean): Unit = {
    var i = 0 // warn, the read only produces the new value
    i = if (b) i + 1 else 0
  }
}

object SelfAssignInBranch {
  def go(): Unit = {
    var i = 0 // warn, the branch assigns to i itself, which the assignment then overwrites
    i = {
      if (i > 0) i = 1
      0
    }
  }
}

object NestedAssigns {
  import util.chaining.*
  def go: Unit = {
    var i = 0 // the inner assignment's right hand side prints the old value, which reads it
    i = {
      val j = 42
      i = j + i.tap(println)
      27
    }
  }
}

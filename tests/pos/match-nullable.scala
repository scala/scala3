//> using options -Yexplicit-nulls

import language.experimental.captureChecking

sealed trait S
case class C(x: Int, y: Int) extends S

object O:
  def foo(): C | Null = ???
  def m() = foo() match
    case null => 123
    case C(_, x) => x + 2
    case _ => 1
    

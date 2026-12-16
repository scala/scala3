//> using options -Werror

// The warnings about `_` (E237) and `=>` (E238) in imports and exports can be
// silenced with `@nowarn` on an enclosing definition

import scala.annotation.nowarn

@nowarn("id=E237")
object Wildcards:
  import scala.collection.mutable._
  export scala.util.Try._

@nowarn("id=E238")
object Renamings:
  import scala.collection.immutable.{List => L}
  export scala.util.{Left => Le}

@nowarn
def f =
  import scala.math._
  import scala.util.{Right => R}
  1

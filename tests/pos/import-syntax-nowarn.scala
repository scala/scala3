//> using options -Werror

// The warnings about `_` and `=>` in imports and exports can be silenced with
// `@nowarn` on an enclosing definition

import scala.annotation.nowarn

@nowarn("msg=is no longer supported")
object O:
  import scala.collection.mutable._
  import scala.collection.immutable.{List => L}
  export scala.util.Try._
  export scala.util.{Left => Le}

@nowarn
def f =
  import scala.math._
  import scala.util.{Right => R}
  1

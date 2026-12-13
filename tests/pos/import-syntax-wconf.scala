//> using options -Werror "-Wconf:msg=is no longer supported for a wildcard:s,msg=renaming .* is no longer supported:s"

// The warnings about `_` and `=>` in imports and exports can be silenced with `-Wconf`

import scala.collection.mutable._
import scala.collection.immutable.{List => L, _}

object O:
  export scala.util.Try._
  export scala.util.{Left => Le}

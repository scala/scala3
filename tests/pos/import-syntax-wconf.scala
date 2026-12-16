//> using options -Werror -Wconf:id=E237:s,id=E238:s

// The warnings about `_` (E237) and `=>` (E238) in imports and exports can be
// silenced with `-Wconf`

import scala.collection.mutable._
import scala.collection.immutable.{List => L, _}

object O:
  export scala.util.Try._
  export scala.util.{Left => Le}

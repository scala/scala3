// Implementations of deferred givens must be emitted in a deterministic order (#27766)

import scala.compiletime.deferred

trait Show[A]
class C1; object C1 { given Show[C1]() }
class C2; object C2 { given Show[C2]() }
class C3; object C3 { given Show[C3]() }
class C4; object C4 { given Show[C4]() }
class C5; object C5 { given Show[C5]() }
class C6; object C6 { given Show[C6]() }
class C7; object C7 { given Show[C7]() }
class C8; object C8 { given Show[C8]() }

trait Needs:
  given s01: Show[C1] = deferred
  given s02: Show[C2] = deferred
  given s03: Show[C3] = deferred
  given s04: Show[C4] = deferred
  given s05: Show[C5] = deferred
  given s06: Show[C6] = deferred
  given s07: Show[C7] = deferred
  given s08: Show[C8] = deferred

class Impl extends Needs

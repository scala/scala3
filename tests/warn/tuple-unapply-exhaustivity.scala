// Exhaustivity and reachability of `Tuple(...)` patterns

// Statically known arity: typed `unapply` overloads
def known2(t: (Int, Int)) = t match
  case Tuple(a, b) => a + b

def known1(t: Tuple1[Int]) = t match
  case Tuple(a) => a

def knownUnreachable(t: (Int, Int)) = t match
  case Tuple(a, b) => 1
  case Tuple(1, b) => 2 // warn

// Mixed with tuple patterns: `Tuple(p1, ..., pn)` has the space of `(p1, ..., pn)`
def mixedKnown(t: (Boolean, Int)) = t match
  case Tuple(true, b) => 1
  case (false, b) => 2

def mixedKnownReversed(t: (Boolean, Int)) = t match
  case (true, b) => 1
  case Tuple(false, b) => 2

def mixedKnown1(t: Tuple1[Boolean]) = t match
  case Tuple(true) => 1
  case Tuple1(false) => 2

def mixedKnownUnreachable(t: (Boolean, Int)) = t match
  case Tuple(true, _) => 1
  case (true, _) => 2 // warn
  case _ => 3

def mixedEmptyUnreachable(t: EmptyTuple) = t match
  case EmptyTuple => 1
  case Tuple() => 2 // warn

def untupled(t: Tuple1[(Int, Int)]) = t match
  case Tuple(a, b) => a + b

// Statically unknown arity: `unapplySeq`
def anyArity(t: Tuple) = t match
  case Tuple(xs*) => xs.length

def emptyOrNonEmpty(t: Tuple) = t match
  case Tuple() => 0
  case Tuple(x, xs*) => 1

def mixedWithCons(t: Tuple) = t match
  case EmptyTuple => 0
  case Tuple(x, xs*) => 1

def mixedWithTupleAndCons(t: Tuple) = t match
  case (a, b) => 2
  case Tuple() => 0
  case h *: tl => 1

def nonEmpty(t: NonEmptyTuple) = t match
  case Tuple(x, xs*) => 1

def byHead(t: Tuple) = t match
  case Tuple(1, _*) => 0
  case Tuple(_, _*) => 1
  case Tuple() => 2

def missingLonger(t: Tuple) = t match // warn
  case Tuple() => 0
  case Tuple(x) => 1

def missingHead(t: Tuple) = t match // warn
  case Tuple(1, _*) => 0
  case Tuple() => 1

def emptyUnreachable(t: Tuple) = t match
  case Tuple() => 0
  case EmptyTuple => 1 // warn
  case _ => 2

def fixedUnreachable(t: Tuple) = t match
  case Tuple(_, _*) => 0
  case Tuple(a, b) => 1 // warn
  case _ => 2

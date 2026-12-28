trait Arg
trait Ret

// A given type is a simple type because arrow for given syntax is same as function type arrow.
// Only in this example could "leading parens" disambiguate the first arrow.

given () => Arg => Ret = ??? // error
given what: () => Arg => Ret = ??? // error
given what4: Arg => () => Ret = ??? // error

// ambiguous but not handled

given what1: () => (Arg => Ret) = ???
// implicit def what(): (Arg => Ret) = ???

given what2: (() => Arg) => Ret = ???
// implicit def what(ctx: () => Arg): Ret = ???

given what3: (() => Arg => Ret) = ???
// implicit lazy val: (() => Arg => Ret) = ???

object Givens:
  given () => Arg => Ret = ??? // error
  given what: () => Arg => Ret = ??? // error
  given what4: Arg => () => Ret = ??? // error

  // ambiguous but not handled

  given what1: () => (Arg => Ret) = ???
  // implicit def what(): (Arg => Ret) = ???

  given what2: (() => Arg) => Ret = ???
  // implicit def what(ctx: () => Arg): Ret = ???

  given what3: (() => Arg => Ret) = ???
  // implicit lazy val: (() => Arg => Ret) = ???

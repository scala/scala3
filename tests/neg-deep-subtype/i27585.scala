// Failing comparisons of an intersection that contains a union with another union
// must not be exponential in the number of alternatives of the unions either.

trait E1
trait E2
trait E3
trait E4
trait E5
trait E6
trait E7
trait E8
trait E9
trait E10
trait E11
trait E12
trait E13
trait E14
trait E15
trait E16
trait E17
trait E18
trait E19
trait E20
trait E21
trait E22
trait E23
trait E24

type Entity =
  E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
  E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
  E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24

def missing[T](x: T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)): T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23) = x // error

def missingAlias[T](x: T & Entity): T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23) = x // error

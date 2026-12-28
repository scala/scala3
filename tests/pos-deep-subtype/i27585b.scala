// Comparing an intersection that contains a union with another union
// must not be exponential in the number of alternatives of the unions.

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
trait E25

type Entity =
  E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
  E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
  E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24

class Box[A <: Entity]
class Inv[A]
class K

def aliasOnRight[T](x: T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)): T & Entity = x

def unionFirst[T](x: (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24) & T): Entity & T = x

def twoAbstract[S, T](x: S & T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)): S & T & Entity = x

def nested[S, T](x: T & (S & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24))): Entity = x

def concrete(x: K & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)): K & Entity = x

def inUnion[T](x: (T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)) | E25): Entity | E25 = x

def reordered[T](x: T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)): T & (
    E24 | E23 | E22 | E21 | E20 | E19 | E18 | E17 |
    E16 | E15 | E14 | E13 | E12 | E11 | E10 | E9 |
    E8 | E7 | E6 | E5 | E4 | E3 | E2 | E1) = x

def widerUnion[T](x: T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)): Entity | E25 = x

def invariant[T](x: Inv[T & Entity]): Inv[T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)] = x

def bounded[T](x: Box[T & Entity]): Box[T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)] = x

// Like i27585b.scala, but with the union on the right nested in aliases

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

type L1 = E1
type L2 = L1 | E2
type L3 = L2 | E3
type L4 = L3 | E4
type L5 = L4 | E5
type L6 = L5 | E6
type L7 = L6 | E7
type L8 = L7 | E8
type L9 = L8 | E9
type L10 = L9 | E10
type L11 = L10 | E11
type L12 = L11 | E12
type L13 = L12 | E13
type L14 = L13 | E14
type L15 = L14 | E15
type L16 = L15 | E16
type L17 = L16 | E17
type L18 = L17 | E18
type L19 = L18 | E19
type L20 = L19 | E20
type L21 = L20 | E21
type L22 = L21 | E22
type L23 = L22 | E23
type L24 = L23 | E24

type R24 = E24
type R23 = E23 | R24
type R22 = E22 | R23
type R21 = E21 | R22
type R20 = E20 | R21
type R19 = E19 | R20
type R18 = E18 | R19
type R17 = E17 | R18
type R16 = E16 | R17
type R15 = E15 | R16
type R14 = E14 | R15
type R13 = E13 | R14
type R12 = E12 | R13
type R11 = E11 | R12
type R10 = E10 | R11
type R9 = E9 | R10
type R8 = E8 | R9
type R7 = E7 | R8
type R6 = E6 | R7
type R5 = E5 | R6
type R4 = E4 | R5
type R3 = E3 | R4
type R2 = E2 | R3
type R1 = E1 | R2

type Or[A, B] = A | B

def leftNested[T](x: T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)): T & L24 = x

def rightNested[T](x: T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)): T & R1 = x

def applied[T](x: T & (
    E1 | E2 | E3 | E4 | E5 | E6 | E7 | E8 |
    E9 | E10 | E11 | E12 | E13 | E14 | E15 | E16 |
    E17 | E18 | E19 | E20 | E21 | E22 | E23 | E24)): T & Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[Or[
    E1, E2], E3], E4], E5], E6], E7], E8], E9], E10], E11], E12], E13], E14], E15], E16],
    E17], E18], E19], E20], E21], E22], E23], E24] = x

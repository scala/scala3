// Wildcard export forwarders must be emitted in a deterministic order (#27766)

trait Api[A]:
  def m01: A
  def m02: A
  def m03: A
  def m04: A
  def m05: A
  def m06: A
  def m07: A
  def m08: A

class W(underlying: Api[Int]):
  export underlying.*

trait Plain:
  def m01: Int
  def m02: Int
  def m03: Int
  def m04: Int
  def m05: Int
  def m06: Int
  def m07: Int
  def m08: Int

class P(underlying: Plain):
  export underlying.*

trait WithTypeMember:
  type T
  def m01: Int
  def m02: Int
  def m03: Int
  def m04: Int
  def m05: Int
  def m06: Int
  def m07: Int
  def m08: Int

class TM(underlying: WithTypeMember):
  export underlying.{T as _, *}

trait OverloadsBase:
  def f(x: Long): Int
  def g: Int

trait Overloads extends OverloadsBase:
  def f(x: Int): Int
  def f(x: String): Int
  def g(x: Int): Int
  def m01: Int
  def m02: Int
  def m03: Int
  def m04: Int
  def m05: Int

class O(underlying: Overloads):
  export underlying.*

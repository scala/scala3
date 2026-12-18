package p
import caps.ExclusiveCapability

class File extends ExclusiveCapability

class Base(f: File^):
  self =>
  val g = () => f

class BaseGen[A](f: File^):
  self =>
  val g = () => f

class PureBase:
  self =>
  val x: PureBase = self

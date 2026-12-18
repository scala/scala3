import language.experimental.captureChecking

class IO extends caps.SharedCapability

object Types:
  sealed abstract class Type:
    def toNonNullable: Type

  final class Bad(io: IO) extends Type:
    def toNonNullable: this.type = this  // error
    def use() = io

  final class Bad2(io: IO) extends Type:
    def use() = io
    def toNonNullable: this.type = this  // error

import language.experimental.captureChecking

// An override with result type `this.type` constrains the inferred self type
// of a final class or object to conform to the overridden result type.
object Types:
  sealed abstract class Type:
    def toNonNullable: Type

  case object AnyNotNullType extends Type:
    def toNonNullable: this.type = this

  object Plain extends Type:
    def toNonNullable: this.type = this

  final case class RecordType(fields: List[Int]) extends Type:
    def toNonNullable: this.type = this

  final class A extends Type:
    def toNonNullable: this.type = this

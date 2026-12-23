package test
import language.experimental.captureChecking

// None of these objects uses a capability, so all of them should be pure.
// But TypeRef and NamedType refer to each other, and TypeRef also refers to
// TypeBounds, which is checked only later. When dealiasMap is checked, the
// self type capture sets of TypeRef and NamedType are already solved and
// contain TypeBounds, whose capture set is still unknown. So TypeRef counts
// as a capability, which a pure object may not use.
object Types:
  private object TypeRef:
    def apply(x: Int): Int = if x > 0 then NamedType(x - 1) else TypeBounds(x)
  private object NamedType:
    def apply(x: Int): Int = TypeRef(x)
  private object dealiasMap extends caps.Pure:
    def apply(x: Int): Int = TypeRef(x)
  private object TypeBounds:
    def apply(x: Int): Int = x

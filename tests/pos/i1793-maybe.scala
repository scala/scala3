//> using options -Yexplicit-nulls
import language.experimental.errorHandling
object Test {
  import scala.ref.WeakReference
  def unapply[T <: AnyRef](wr: WeakReference[T]): T? = {
    val x: T = wr.underlying.get
    if x != null then Ok(x) else null // `T <: AnyRef` could be a maybe value, so no implicit widening
  }
}

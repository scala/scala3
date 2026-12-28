trait Base:
  def register[A](instance: A): Unit

trait Impl:
  self: Base =>
  inline override def register[A](instance: A): Unit = println(instance)

class Session extends Base with Impl

@main def Test() =
  val session = Session()
  session.register("direct")
  val base: Base = session
  base.register("through Base")
  base.register(42)

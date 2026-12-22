package p {
  class Base(x: Any)

  object Obj extends Base(holder)

  object holder:
    export p.Obj

  object Keys extends Base(Impl)

  trait Api:
    export p.Keys

  object Impl extends Api
}

object Test:
  def main(args: Array[String]): Unit =
    // The exporting objects get initialized while the exported ones are still under construction.
    p.Obj
    assert(p.holder.Obj eq p.Obj)
    p.Keys
    assert(p.Impl.Keys eq p.Keys)

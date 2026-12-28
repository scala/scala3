// Compiled with `-sourcepath tests/pos-special/i27714/sourcepath`,
// so `p.Plain` is loaded from the source path.
class Test {
  val viaNew = new p.Plain(1)
  val viaCreator = p.Plain(2)
  val viaImport = {
    import p.Plain
    Plain(3)
  }
}

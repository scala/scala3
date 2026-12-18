import scala.collection.mutable.ListBuffer
class Foo {
  val zipped: ListBuffer[(String, Int)] = ListBuffer.empty
  val unzipped:  (ListBuffer[String], ListBuffer[Int]) = zipped.unzip
}

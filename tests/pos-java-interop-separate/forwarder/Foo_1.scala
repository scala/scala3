import java.util.List

trait Foo {
  val x: List[String] = List.of()
}
abstract class Bar extends Foo


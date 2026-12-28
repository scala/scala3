package p
import scala.language.implicitConversions

trait Parsers:
  final class Parser[+T]:
    def ~>[U](q: => Parser[U]): Parser[U] = Parser[U]()
    def <~[U](q: => Parser[U]): Parser[T] = this
    def ^^[U](f: T => U): Parser[U] = Parser[U]()
    def |[U >: T](q: => Parser[U]): Parser[U] = this
  implicit def literal(s: String): Parser[String] = Parser[String]()

case class F(e: Int)

object P extends Parsers:
  lazy val expr: Parser[Int] = Parser[Int]()
  lazy val function: Parser[Any] =
    "f0(" ~> expr <~ ")" ^^ F.apply | // error
    "f1(" ~> expr <~ ")" ^^ F.apply |
    "f2(" ~> expr <~ ")" ^^ F.apply |
    "f3(" ~> expr <~ ")" ^^ F.apply |
    "f4(" ~> expr <~ ")" ^^ F.apply |
    "f5(" ~> expr <~ ")" ^^ F.apply |
    "f6(" ~> expr <~ ")" ^^ F.apply |
    "f7(" ~> expr <~ ")" ^^ F.apply |
    "f8(" ~> expr <~ ")" ^^ F.apply |
    "f9(" ~> expr <~ ")" ^^ F.apply |
    "f10(" ~> expr <~ ")" ^^ F.apply |
    "f11(" ~> expr <~ ")" ^^ F.apply |
    "f12(" ~> expr <~ ")" ^^ F.apply |
    "f13(" ~> expr <~ ")" ^^ F.apply |
    "f14(" ~> expr <~ ")" ^^ F.apply |
    "f15(" ~> expr <~ ")" ^^ F.apply |
    "f16(" ~> expr <~ ")" ^^ F.apply |
    "f17(" ~> expr <~ ")" ^^ F.apply |
    "f18(" ~> expr <~ ")" ^^ F.apply |
    "f19(" ~> expr <~ ")" ^^ F.apply |
    "f20(" ~> expr <~ ")" ^^ F.apply |
    "f21(" ~> expr <~ ")" ^^ F.apply |
    "f22(" ~> expr <~ ")" ^^ F.apply |
    "f23(" ~> expr <~ ")" ^^ F.apply |
    "f24(" ~> expr <~ ")" ^^ F.apply |
    "f25(" ~> expr <~ ")" ^^ F.apply |
    "f26(" ~> expr <~ ")" ^^ F.apply |
    "f27(" ~> expr <~ ")" ^^ F.apply |
    "f28(" ~> expr <~ ")" ^^ F.apply |
    "f29(" ~> expr <~ ")" ^^ F.apply |
    "f30(" ~> expr <~ ")" ^^ F.apply |
    "f31(" ~> expr <~ ")" ^^ F.apply |
    "f32(" ~> expr <~ ")" ^^ F.apply |
    "f33(" ~> expr <~ ")" ^^ F.apply |
    "f34(" ~> expr <~ ")" ^^ F.apply |
    "f35(" ~> expr <~ ")" ^^ F.apply |
    "f36(" ~> expr <~ ")" ^^ F.apply |
    "f37(" ~> expr <~ ")" ^^ F.apply |
    "f38(" ~> expr <~ ")" ^^ F.apply |
    "f39(" ~> expr <~ ")" ^^ F.apply |
    "f40(" ~> expr <~ ")" ^^ F.apply |
    "f41(" ~> expr <~ ")" ^^ F.apply |
    "f42(" ~> expr <~ ")" ^^ F.apply |
    "f43(" ~> expr <~ ")" ^^ F.apply |
    "f44(" ~> expr <~ ")" ^^ F.apply |
    "f45(" ~> expr <~ ")" ^^ F.apply |
    "f46(" ~> expr <~ ")" ^^ F.apply |
    "f47(" ~> expr <~ ")" ^^ F.apply |
    "f48(" ~> expr <~ ")" ^^ F.apply |
    "f49(" ~> expr <~ ")" ^^ F.apply |
    "f50(" ~> expr <~ ")" ^^ F.apply |
    "f51(" ~> expr <~ ")" ^^ F.apply |
    "f52(" ~> expr <~ ")" ^^ F.apply |
    "f53(" ~> expr <~ ")" ^^ F.apply |
    "f54(" ~> expr <~ ")" ^^ F.apply

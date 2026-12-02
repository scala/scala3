enum Box[F[_], A]:
  case Opt[A](v: Option[A]) extends Box[Option, A]
  case Lst[A](v: List[A]) extends Box[List, A]

def unwrap[F[_], A](b: Box[F, A]): F[A] = b match
  case Box.Opt(v) => v
  case Box.Lst(v) => v

def wrong1[F[_], A](b: Box[F, A]): F[A] = b match
  case Box.Opt(v) => List(v.get) // error

def wrong2[F[_]](x: F[Int]): F[String] = x match
  case o: Option[Int] => Some("") // error

def wrong3[F[_]](x: F[Int], y: F[String]): Unit = (x, y) match
  case (a: Option[Int], b: List[String]) => val z: F[Int] = a // error

def ok[F[_]](x: F[Int]): Int = x match
  case o: Option[Int] => o.getOrElse(0)
  case l: List[Int] => l.sum
  case _ => 0

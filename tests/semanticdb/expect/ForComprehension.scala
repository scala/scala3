package example

class ForComprehension {
  for {
    a <- List(1)
    b <- List(1)
    if b > 1
    c = a + b
  } yield (a, b, c)
  for {
    a <- List(1)
    b <- List(a)
    if (
      a,
      b
    ) == (1, 2)
    (
      c,
      d
    ) <- List((a, b))
    if (
      a,
      b,
      c,
      d
    ) == (1, 2, 3, 4)
    e = (
      a,
      b,
      c,
      d
    )
    if e == (1, 2, 3, 4)
    f <- List(e)
  } yield {
    (
      a,
      b,
      c,
      d,
      e,
      f
    )
  }
  for x <- List(1) yield x + 1
  for x <- List(1) do println(x)
  for x <- List(1); y <- List(x) yield x + y
  for x <- List(1) if x > 0 yield x + 1
  for x <- List(1); y = x + 1; z <- List(y) yield z
  for (a, b) <- List((1, 2)) yield a + b
  for case Some(a) <- List(Option(1)) yield a
  for c <- "ab" do println(c)
  for x <- List(1) yield for y <- List(x) yield y
  for x <- List(1) yield x
  for x <- (List(1)) yield x
  for x <- (for y <- List(1) yield y) yield x
  for y = 1; x <- List(y) yield x
  for x <- List(1); y = x; if y > 0 yield y
  for x <- Array(1) yield x
  for x <- List(1).map(i => i) yield x
  for r <- List(Array(1)); x <- r yield x
  for x <- List(1) yield for y = x; z <- List(y) yield z
  for p <- List((1, 2)) yield p match { case (a, b) => a + b }
  for case Some(a) <- List(Option(1)) if a > 0 yield a
  for x <- Array(1); y = x; if y > 0 yield y
  for x <- (for y = 1; z <- List(y) yield z) yield x
  for x <- List(1); y = (for z <- List(x) yield z); w <- y yield w
  for y = (for z <- List(1) yield z); x <- y yield x

  def arrayView: Seq[Int] = for x <- Array(1) yield x

  def arrayBlock: Seq[Int] = for y = 1; x <- Array(y) yield x

  def checkWithImplicits(using scala.concurrent.ExecutionContext) =
    for case Some(a) <- scala.concurrent.Future(Option(1)) yield a

  def usingBlock(using ForComprehension.Ctx) =
    import ForComprehension.Box
    for y = 1; a <- Box(y) yield a

  def unitFor(): Unit = for y = 1; x <- List(y) yield x

  def refinedTypeArg = for x <- List(1) yield ForComprehension.mk(x)

  def refinedTypeArgParens = for x <- (List(1)) yield ForComprehension.mk(x)

  def viewWithImplicits(using ForComprehension.Ctx) =
    import ForComprehension.{Plain, toPlainOps}
    for x <- Plain(1); y = x; if y > 0 yield y

  def givenExtension =
    import ForComprehension.{G, given}
    for x <- G(1) yield x

  def usingArgs(using ForComprehension.Ctx) =
    import ForComprehension.Box
    for a <- Box(1); b <- Box(a) yield a + b

  def extensions =
    import ForComprehension.{Opt, map, flatMap}
    for a <- Opt(1); b <- Opt(a) yield a + b
    for a <- (Opt(1)) yield a
    for a <- (
      Opt(1)
    ) yield a

  def defaultArgument(using ForComprehension.Ctx) = for x <- ForComprehension.d yield x

  for case Some(a) <- List(Option(1)); b = a; if b > 0 yield b

  def liftedGenerator(using ForComprehension.Ctx) =
    import ForComprehension.E
    for x <- ForComprehension.D(1) yield x
    for x <- ForComprehension.D(1) if x > 0 yield x
    for a <- ForComprehension.d; b <- ForComprehension.D(a) yield a + b
    for case Some(a) <- ForComprehension.D(Option(1)) yield a
    for x <- E(1) yield x

  def repeatedArgument(using ForComprehension.Ctx) = for x <- ForComprehension.v yield x

  def liftedNested(using ForComprehension.Ctx) =
    for x <- ForComprehension.D(1); y = x; if y > 0 yield y
    for y = 1; x <- ForComprehension.D(y) yield x

  def liftedUnit(using ForComprehension.Ctx): Unit = for x <- ForComprehension.D(1) yield x
}

object ForComprehension {
  class Ctx
  class Box[A](val a: A) {
    def map[B](f: A => B)(using Ctx): Box[B] = Box(f(a))
    def flatMap[B](f: A => Box[B])(using Ctx): Box[B] = f(a)
  }
  class Opt[A](val a: A)
  extension [A](o: Opt[A]) {
    def map[B](f: A => B): Opt[B] = Opt(f(o.a))
    def flatMap[B](f: A => Opt[B]): Opt[B] = f(o.a)
    def twice: Opt[A] = map(x => x)
  }
  trait Foo { type T }
  def mk(i: Int): Foo { type T = Int } = ???
  class Plain[A](val a: A) {
    def map[B](f: A => B): Plain[B] = Plain(f(a))
  }
  class PlainOps[A](p: Plain[A]) {
    def withFilter(f: A => Boolean): Plain[A] = p
  }
  import scala.language.implicitConversions
  implicit def toPlainOps[A](p: Plain[A])(implicit c: Ctx): PlainOps[A] = PlainOps(p)
  class G[A](val a: A)
  trait Functor[F[_]] {
    extension [A](fa: F[A]) def map[B](f: A => B): F[B]
  }
  given Functor[G] = new Functor[G] {
    extension [A](fa: G[A]) def map[B](f: A => B): G[B] = G(f(fa.a))
  }
  class D[A](val a: A) {
    def map[B](f: A => B, n: Int = 0)(using Ctx): D[B] = D(f(a))
    def flatMap[B](f: A => D[B], n: Int = 0)(using Ctx): D[B] = f(a)
    def withFilter(p: A => Boolean, n: Int = 0): D[A] = this
  }
  val d: D[Int] = D(1)
  class E[A](val a: A)
  object E {
    extension [A](e: E[A]) def map[B](f: A => B, n: Int = 0): E[B] = E(f(e.a))
  }
  class V[A](val a: A) {
    def map[B](f: A => B, tags: String*)(using Ctx): V[B] = V(f(a))
  }
  val v: V[Int] = V(1)
}

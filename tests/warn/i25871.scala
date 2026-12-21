//> using options -Wunused:imports

def x[T: scala.reflect.ClassTag] = ???

def y[A: X.B] = ???

object X {
  trait B[A]
  object B {
    given [A] => B[A]
  }
}

object lib:
  trait Dep[T]
  trait Dec[A]
  object Dec:
    given Dec[Long] = new Dec[Long] {}
    given [T] => Dep[T] => Dec[T]
  object Givens:
    given Dep[Int]

  def make[A](using Dec[A]): Int = 1
end lib

object Test:
  locally:
    import scala.reflect.ClassTag // warn
    val _ = x[Int] // synthetic selection ClassTag.apply doesn't resolve to import
  locally:
    import scala.reflect.ClassTag
    val _ = x[Int](using ClassTag[Int](classOf[Int]))
  locally:
    import scala.reflect.ClassTag
    val _ = x[Int](using summon[ClassTag[Int]])
  locally:
    import X.B // warn
    val _ = y[Int]
  locally:
    import lib.Dec // warn
    val _ = lib.make[Long]
  locally:
    import lib.Dec.given
    val _ = lib.make[Long]
  locally:
    import lib.Dec.given_Dec_Long
    val _ = lib.make[Long]
  locally:
    import lib.Dec.given_Dec_Long
    val _ = lib.make[Long](using given_Dec_Long)
  locally:
    import lib.Dec // warn
    import lib.Givens.given
    val _ = lib.make[Int]

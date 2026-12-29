object Opaque:
  opaque type Of[U] = Long

type Alias[U] = Opaque.Of[U]

class Repo[F[_]]

class X:
  val r = new Repo[Alias]

object Test:
  def main(args: Array[String]): Unit =
    classOf[X].getMethods.toList.filter(_.getName == "r").map(_.getGenericReturnType.toString).foreach(println)

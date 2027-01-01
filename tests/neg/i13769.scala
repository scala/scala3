//> using options -source 3.10

val tup = (1, "s")
val te = tup.map((x: _ <: Int) => List(x)) // error

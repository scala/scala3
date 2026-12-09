//> using options -deprecation -Werror

given {}:
  extension [T](t: T) def hello: String = s"hello, I am $t"

@main def Test =
  println(23.hello)

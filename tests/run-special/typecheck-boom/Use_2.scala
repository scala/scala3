@main def Test =
  val errors = scala.compiletime.testing.typeCheckErrors("boom") // nopos-error
  errors.foreach(e => println(e.lineContent))

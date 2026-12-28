//> using options -Werror

// None of these handlers is reported without `-Wunreasonable-catch`.

def foo(): Unit = ???

def test(): Unit =
  try foo()
  catch case _: Throwable => ()

  try foo()
  catch case t: Throwable => println(t)

  try foo()
  catch case _: Error => ()

  try foo()
  catch case _ => ()

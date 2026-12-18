import language.experimental.captureChecking
import caps.*

@main def attack(): Unit =
  val secret = Boxed("TOP-SECRET")
  val out = secret.map(user.sneaky) // error
  val out2 = secret.map(privEnv.sneaky) // error
  val u = new UserClass
  val out3 = secret.map(u.sneaky) // error
  println(out.value)

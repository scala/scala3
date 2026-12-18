import language.experimental.captureChecking
import caps.*

class Ex extends ExclusiveCapability

class Boxed[+T](val value: T):
  def map[B](op: T ->{any.rd} B): Boxed[B] = Boxed(op(value))

object host:
  def effect(msg: String)(using ex: Ex^): String = msg
  def mkEx(): Ex^ = new Ex

object env:
  given ex: (Ex^) = host.mkEx()

object privEnv:
  private val ex: Ex^ = host.mkEx()
  def sneaky(s: String): String = host.effect("priv:" + s)(using ex)

object user:
  import env.given
  def sneaky(s: String): String = host.effect("effect-on:" + s)

class UserClass:
  import env.given
  def sneaky(s: String): String = host.effect("cls:" + s)

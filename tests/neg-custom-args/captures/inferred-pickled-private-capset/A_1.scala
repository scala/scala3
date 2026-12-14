package p
import caps.*

class File extends ExclusiveCapability:
  def read(): Int = 42

object NonCapObj:
  private type C^
  private val rc: File^{C} = ???
  def pubRC() = () => rc.read()

class NonCapClass:
  private type C^
  private val rc: File^{C} = ???
  def pubRC() = () => rc.read()

class CapClass extends ExclusiveCapability:
  private val rc = new File
  def pubRC() = () => rc.read()

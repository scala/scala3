import scala.scalajs.wasm
import scala.scalajs.wasm.annotation.*
import scala.scalajs.wasm.native

object ImportBody {
  @WasmImport("env", "f")
  def imported(x: Int): Int = x // error

  @WasmImport("env", "g")
  def importedUnit(): Unit = () // error

  @WasmImport("env", "h")
  def importedOK(x: Int): Int = wasm.native // ok

  @WasmImport("env", "i")
  def importedUnitOK(): Unit = native // ok
}

package erasedparams

import scala.language.experimental.erasedDefinitions

object ErasedParams:
  val l1 = (erased ev: Int) => 0
  type F = (erased fa: Int, erased fb: Int) => Int

package erasedparams

import scala.language/*->scala::language.*/.experimental/*->scala::language.experimental.*/.erasedDefinitions/*->scala::language.experimental.erasedDefinitions.*/

object ErasedParams/*<-erasedparams::ErasedParams.*/:
  val l1/*<-erasedparams::ErasedParams.l1.*/ = (erased ev: Int/*->scala::Int#*/) => 0
  type F/*<-erasedparams::ErasedParams.F#*/ = (erased fa: Int/*->scala::Int#*/, erased fb/*<-erasedparams::ErasedParams.F#apply().(fb)*/: Int/*->scala::Int#*/) => Int/*->scala::Int#*/

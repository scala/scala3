package example

import scala.language/*->scala::language.*/.`3.3`/*->scala::language.`3.3`.*/

class ForComprehensionSource33/*<-example::ForComprehensionSource33#*/ {
  for (a/*<-local1*/, b/*<-local2*/) <- List/*->scala::package.List.*/((1, 2)) yield a/*->local1*/ +/*->scala::Int#`+`(+4).*/ b/*->local2*/
}

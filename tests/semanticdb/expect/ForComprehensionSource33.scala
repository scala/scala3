package example

import scala.language.`3.3`

class ForComprehensionSource33 {
  for (a, b) <- List((1, 2)) yield a + b
}

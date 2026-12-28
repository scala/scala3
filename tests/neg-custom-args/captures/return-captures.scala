import language.experimental.separationChecking
import caps.Mutable

class Ref extends Mutable

def test(b: Boolean, r: Ref^, s: Ref^): Ref^{r} =
  if b then return s // error
  r

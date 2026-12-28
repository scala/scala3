import language.experimental.separationChecking
import caps.Mutable

class Ref extends Mutable

def test1(r: Ref^): Ref^ = // error, hides parameter r
  return r

def test2(b: Boolean, r: Ref^): Ref^ = // error, hides parameter r
  if b then return r
  Ref()

def test3(b: Boolean, r: Ref^): Ref =
  if b then return Ref() // ok, result is read-only
  Ref()

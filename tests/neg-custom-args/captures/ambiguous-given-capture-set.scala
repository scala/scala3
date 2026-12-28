import language.experimental.captureChecking
import scala.annotation.implicitAmbiguous

trait C
trait T[X]
class D

// Given instances are resolved during typer, which does not look at capture sets.
// Alternatives that differ only in their capture sets are therefore ambiguous.
// The error gets a note if the expected type asks for a specific capture set.

def usingParam(using a: C^, b: C^): Unit =
  def foo(using C^{a}): Unit = ()
  foo  // error

def summoned(using a: C^, b: C^): Unit =
  summon[C^{a}]  // error

def constructor(using a: C^, b: C^): Unit =
  class K(using C^{a})
  new K  // error

def givenDefs(a: C^, b: C^): Unit =
  given g1: (C^{a}) = a
  given g2: (C^{b}) = b
  summon[C^{a}]  // error

def severalElems(a: C^, b: C^)(using x: C^{a}, y: C^{b}): Unit =
  summon[C^{a, b}]  // error

def captureSetParam[X^](using a: C^{X}, b: C^): Unit =
  summon[C^{X}]  // error

def inTypeArg(a: C^, b: C^)(using x: T[C^{a}], y: T[C^{b}]): Unit =
  summon[T[C^{a}]]  // error

def functionType(c: C^)(using f: Int ->{c} Int, g: Int => Int): Unit =
  summon[Int ->{c} Int]  // error

def nested(a: C^)(using x: C^{a}, y: C^): Unit =
  given d: (C^{a}) => D = D()
  summon[D]  // error

def customMessage(a: C^, b: C^): Unit =
  given g1: T[C^{a}] = ???
  @implicitAmbiguous("custom message")
  given g2: T[C^{b}] = ???
  summon[T[C^{a}]]  // error

// No note if the expected type does not ask for a specific capture set

def universal(using a: C^, b: C^): Unit =
  summon[C^]  // error

def explicitUniversal(using a: C^, b: C^): Unit =
  summon[C^{caps.any}]  // error

def impureFunction(using f: Int => Int, g: Int => Int): Unit =
  summon[Int => Int]  // error

def pureExpected(using a: C^, b: C^): Unit =
  summon[C]  // error

def noCaptureSets(using a: T[Int], b: T[Int]): Unit =
  summon[T[Int]]  // error
